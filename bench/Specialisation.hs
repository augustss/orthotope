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

-- The time and allocation of every operation of the nine array modules at
-- Double, of a few of them at narrower elements and at Complex Double too, of
-- the conversions between them and to their generic arrays, of the generic
-- arrays' comparisons, and of the unordered vectors of Data.Array.Internal:
-- each runs at the vector kinds having it, at three sizes, [400, 500], [3, 3]
-- and [0, 3], on the nine views of Call's View at the first two and on all but
-- the window at the empty, the window having no array of no rows, and beside an
-- operation's call are its calls on other inputs, each named for the operation
-- and the input; a call whose input is no view, whose arm accesses none of it
-- or only an outer array that lies alike on every view, or whose arms another
-- row takes on every view runs once a size, as does one whose input lies in
-- its vector as the row's name says on one view but not on every other, or
-- is cut out of an array that fromList builds and so lies alike on every
-- view.  Between them the calls at the two smaller sizes take every arm of
-- the library's code but those that fail, the Left of a conversion to a shape
-- the Shaped modules reject, those no operation reaches, the list instance
-- of Vector, the Data and Generic instances and those that print, parse or
-- generate arrays, the comparison by == of two views that skip elements alike,
-- the slice of a longer vector that normalize and force take, and those that
-- need an element other than Double, Complex Double, Word8, Int16 and Bool or
-- a shape whose extents overflow Int before one of 0.  A row is the family,
-- the operation, the size and the view, and a cell the time of a call with its
-- result forced to normal form or, given --summed, summed, every component
-- taken apart as a client consuming it would, the fastest of three batches of
-- calls, and the bytes a call allocates, both per element of the view at the
-- large size and per call at the others, where what a call costs once shows.
-- Other arguments, if any, select the rows whose names contain one of them.
-- The table is for reading what each call costs a client; between two builds
-- its bytes compare exactly and its times do not, as the paragraph on the
-- table's times below says.  Given --iters N and -m glob PATTERN, as criterion
-- takes them, it makes instead one batch of N calls of the one cell whose name,
-- the row's and the vector kind's joined by a slash, PATTERN matches, and
-- prints the cell's nanoseconds and bytes a call: two runs' instruction counts,
-- at N calls and at 2N, differ by N calls', the process's setup cancelling,
-- where a batch of 5 ms holds a number of calls that varies between builds.
-- This mode is for counting one cell's instructions with a counter run outside
-- the process, where --count below counts many cells inside it.
--
-- Through cabal the options go in --benchmark-options, as in the first line
-- below.  As cabal bench prints lines of its own among the benchmark's, where a
-- later run reads a run's output, run the binary itself, as in the second:
--
--   cabal bench specialisation --benchmark-options='--summed /small/'
--   $(cabal list-bin bench:specialisation) > forced
--
-- Given --cells full or file:PATH, it takes the cells one at a time instead, a
-- cell named by the row's name and the kind's joined by a slash, summed: before
-- a summed one's.  One at a time, the cells are for comparing two builds cell
-- by cell, in runs that can be split over cores, stopped and resumed, whose
-- files --compare reads.  The selection full is every cell to which the tables
-- give a time, the forced table's then the summed one's, in the tables' order,
-- and file:PATH the cells PATH names, one a line named as above, in PATH's
-- order, a PATH that cannot be read or that gives a name twice making the exit
-- 2 before any cell is taken.  Of these --forced or --summed keeps the forced
-- or the summed cells alone, other arguments those whose names contain one of
-- them, and --shard I/K those whose index among the cells kept is I modulo K; a
-- listed name the benchmark does not have goes to the standard error, and the
-- exit is 2.  With --list it prints the names, given --tables each followed by
-- a tab and its N, and measures nothing.  This is for checking a selection, a
-- shard of it or the cells' N before a run takes them.  Otherwise it prints
-- a line a cell as the cell ends, tab-separated: its name, its nanoseconds
-- and its bytes, as its table entry has them, or given --count, its name,
-- its user-space instructions a call of the process's own thread, by Linux's
-- perf_event_open, a status, 0 for a cell counted, 1 for one whose repetitions'
-- differences spread over 1% of its figure and 2 for one not counted, and its
-- bytes a call, by the thread's allocation counter.  The times are the table's,
-- in lines that --out keeps across a stopped run and --compare reads; the
-- counts are for comparing two builds, whose times measure no change.  Each
-- is the lowest count at 2N calls less the lowest at N, over N, of --reps R
-- repetitions, 1 by default: N is --iters N where given, else, given --tables
-- FORCED SUMMED, two tables the benchmark printed, without and with --summed,
-- sized from the cell's time in the table of its mode, a cell kept that has
-- no time there going to the standard error and the exit being 2, else sized
-- from the cell's time taken first as above; sized, N calls take about 20
-- ms, a call taken at 100 ns at least, from 10 to 300000.  The counter takes
-- a batch's calls alone, after the major collection that the bytes' count
-- makes, all in the one process, whose heap earlier batches have used.  A
-- large cell's figure can move with N and with the cells counted before it, so
-- that two counts of such a cell compare only at one N, as --iters or --tables
-- fixes it, and with the same cells before it.  Off Linux, or where the kernel
-- refuses the counter, it says so and gives the bytes alone, and the exit
-- is 2.  Given --out FILE it appends the lines to FILE and passes over the
-- cells FILE has, but for those of status 2, whose lines it removes and which
-- it counts again, so that a run stopped resumes, and given --cpu C it pins
-- the process to CPU C.  The options --shard and --cpu are for spreading one
-- selection over K processes, each on a core and with an --out file of its own,
-- the K files together holding each cell once.  Given --compare A B [N], it
-- compares two such files, B's figures against A's, as Compare says, listing
-- the N worst cells, 20 by default.  It is for judging a change, A being the
-- build before it and B the one after, both counted as the recipes at the end
-- of this comment count them.  Given --compare-bytes FORCED_A SUMMED_A FORCED_B
-- SUMMED_B, the tables of two builds A and B, it prints the cells whose bytes
-- a call differ between them, one a line in A's tables' order and named as
-- file:PATH takes them, passing over a cell to which A's tables give no bytes,
-- and the exit is 2 where a table cannot be read or the two builds' tables list
-- different rows.  Its output is for --cells file:PATH, so that --count counts
-- alone the cells whose bytes a change moved.
--
-- The two tables, forced and summed, are compared and never combined: where
-- they lead to different conclusions about a change, the divergence is
-- investigated, and one that cannot be removed gets a note at the code
-- responsible saying why.
--
-- Each family's calls are written once, in an include file that the C
-- preprocessor instantiates once a vector kind and a size, with the module, the
-- shape and the indices fixed: every call is monomorphic code as a client
-- writes it, literal shapes being a common usage pattern, and none is code
-- polymorphic in the vector kind or in anything else, an unlikely use case the
-- benchmark does not cover.
--
-- Every call applies each operation of the library to all its arguments, a
-- composition, a section or a partial application written as a lambda naming
-- them: GHC inlines an INLINE function only at a call giving it every argument
-- its definition names.
--
-- A property no construction keeps, so check it once a year or every 100
-- commits, whichever comes first: the large size's rows and the small size's
-- take the same arms of the library's code.  It last held on 2026-12-12, on
-- GHC HEAD 10.1.20261120.  Where it fails, widen a call until it holds again,
-- rather than adding a narrow one.  From the package's directory, with the hpc
-- of the GHC that builds it:
--
--   cabal build bench:specialisation --ghc-options=-fhpc --builddir=dist-hpc
--   B=$(find dist-hpc -type f -name specialisation -perm -u+x)
--   rm -f specialisation.tix
--   $B /large/ > /dev/null; mv specialisation.tix large.tix
--   $B /small/ > /dev/null; mv specialisation.tix small.tix
--   P=$(cd .hpc && ls -d orthotope-*-inplace)
--   for t in large small; do
--     hpc draft --hpcdir=.hpc/$P --include=$P: $t.tix > $t.draft; done
--   diff large.draft small.draft
--
-- A run adds to the specialisation.tix it finds, hence the rm.  The diff prints
-- each arm one size never entered and the other did, and nothing where the
-- property holds.
--
-- The table's times measure no change between two builds, loop placement alone
-- moving a reading by more than many a change does, while its bytes compare
-- exactly.  To compare two builds' times, build each on GHC HEAD in a fresh
-- build directory and run the two binaries interleaved, one row a process,
-- pinned to one core.
--
-- To compare two builds' instruction counts, count both builds' cells at the N
-- that one build's tables give, each over the same shards, and compare the two
-- files, $A and $B being the two builds' binaries, here over four cores:
--
--   $A > forced; $A --summed > summed
--   for i in 0 1 2 3; do
--     $A --cells full --count --tables forced summed --shard $i/4 --cpu $i \
--       --out counts.a.$i &
--   done; wait
--   for i in 0 1 2 3; do
--     $B --cells full --count --tables forced summed --shard $i/4 --cpu $i \
--       --out counts.b.$i &
--   done; wait
--   cat counts.a.? > counts.a; cat counts.b.? > counts.b
--   $A --compare counts.a counts.b
--
-- A loop stopped resumes when run again, each process passing over the cells
-- its --out file has.  To count only the cells whose bytes a change moved,
-- compare the two builds' tables and count the cells listed:
--
--   $A > forced.a; $A --summed > summed.a
--   $B > forced.b; $B --summed > summed.b
--   $A --compare-bytes forced.a summed.a forced.b summed.b > moved
--   $A --cells file:moved --count --tables forced.a summed.a --out moved.a
--   $B --cells file:moved --count --tables forced.a summed.a --out moved.b
--   $A --compare moved.a moved.b
module Main (main) where

import Control.Monad (forM_, unless)
import Data.List (isInfixOf, isPrefixOf, tails)
import System.Environment (getArgs)
import System.Exit (ExitCode (..), exitWith)
import System.IO (hPutStr, stderr)
import Text.Printf (printf)

import Call (Form (..))
import Cells (cellFlags, cellsMain, compareBytes)
import Compare (compareFiles)
import Harness (Mode (..), measure)
import qualified Rows

main :: IO ()
main = do
  allArgs <- getArgs
  let summing = "--summed" `elem` allArgs
      mode = if summing then Summing else Forced
  case allArgs of
    _ | any (`elem` ["--help", "-h"]) allArgs -> putStr usage
    ["--compare", a, b] -> compareFiles a b 20 >>= exitWith
    ["--compare", a, b, k] | [(k', "")] <- reads k ->
      compareFiles a b k' >>= exitWith
    ["--compare-bytes", fa, sa, fb, sb] ->
      compareBytes (fa, sa) (fb, sb) >>= exitWith
    _ | "--compare" `elem` allArgs -> error "--compare A B [N]"
      | "--compare-bytes" `elem` allArgs ->
        error "--compare-bytes FORCED_A SUMMED_A FORCED_B SUMMED_B"
      | any (`elem` cellFlags) allArgs -> cellsMain allArgs >>= exitWith
    _ -> case options (filter (/= "--summed") allArgs) of
      (Just k, Just pattern, _) -> counted mode k pattern
      (Nothing, Nothing, args)
        | a : _ <- filter ("--" `isPrefixOf`) args -> unknown a
        | otherwise -> table mode args
      _ -> error "--iters and -m glob go together"

-- What each mode takes and is for, as --help prints it.
usage :: String
usage = unlines
  [ "Usage: specialisation [OPTION...], or through cabal:"
  , "  cabal bench specialisation --benchmark-options='OPTION...'"
  , ""
  , "[--summed] [FILTER...]"
  , "  the table of each call's costs; two builds' bytes compare, times do not"
  , "--iters N -m glob PATTERN [--summed]"
  , "  one batch of N calls of one cell, for an instruction counter run outside"
  , "--cells full|file:PATH [SELECT...] --list [--tables FORCED SUMMED]"
  , "  the names of the cells selected, given tables each with its N, to check"
  , "--cells full|file:PATH [SELECT...] [--out FILE] [--cpu C]"
  , "  each cell timed alone, a line a cell, as its table entry is timed"
  , "--cells full|file:PATH [SELECT...] --count [--reps R] [--out FILE]"
  , "    [--cpu C] [--iters N | --tables FORCED SUMMED]"
  , "  each cell's counts, to compare builds"
  , "--compare A B [N]"
  , "  two runs' lines of cells compared, B's against A's, to judge a change"
  , "--compare-bytes FORCED_A SUMMED_A FORCED_B SUMMED_B"
  , "  the cells whose bytes a call differ between two builds' tables, to count"
  , ""
  , "FILTER selects the rows or cells whose names contain it, and SELECT is a"
  , "FILTER, --forced, --summed or --shard I/K.  The header comment of"
  , "bench/Specialisation.hs describes every option and gives recipes for"
  , "comparing two builds."
  ]

-- An argument starting with -- that the table does not take, failing with
-- the usage.
unknown :: String -> IO ()
unknown a = do
  hPutStr stderr $ "unknown option " ++ a ++ "\n\n" ++ usage
  exitWith $ ExitFailure 2

-- The table of the rows the arguments select.
table :: Mode -> [String] -> IO ()
table mode args = do
  let rows = [ r | r@(row, _, _) <- Rows.rows
                 , null args || any (`isInfixOf` row) args ]
  unless (null rows) $ do
    printf "%-48s %s, the result %s\n" ""
           "ns, then bytes, an element at the large size, a call at the others"
           (case mode of Forced -> "forced"; Summing -> "summed")
    let cols = concatMap (printf "%9s") Rows.kinds :: String
    printf "%-48s %s %s\n" "" cols cols
  forM_ rows $ \ (row, per, cells) -> do
    ms <- mapM (traverse (measure mode Nothing)) (cells Viewed)
    let time = maybe "-" (\ (t, _) -> printf "%.2f" (t / fromIntegral per))
        bytes = maybe "-" (\ (_, a) -> printf "%.2f"
                             (fromIntegral a / fromIntegral per :: Double))
        figures f = concatMap (printf "%9s" . f) ms :: String
    printf "%-48s %s %s\n" row (figures time) (figures bytes)

-- One batch of the given number of calls of the one cell the pattern matches,
-- and the cell's nanoseconds and bytes a call.
counted :: Mode -> Int -> String -> IO ()
counted mode k pattern =
  case [ (cell, c) | (row, _, cells) <- Rows.rows
                   , (kind, Just c) <- zip Rows.kinds (cells Viewed)
                   , let cell = row ++ "/" ++ kind
                   , glob pattern cell ] of
    [(cell, c)] -> do
      (t, a) <- measure mode (Just k) c
      printf "%s %.2f %d\n" cell t a
    cs -> error $ "-m glob matches " ++ show (length cs) ++ " cells, not one"

-- The count of --iters, the pattern of -m glob and the other arguments.
options :: [String] -> (Maybe Int, Maybe String, [String])
options ("--iters" : k : as) = let (_, p, rest) = options as
                               in (Just $! positive k, p, rest)
options ("-m" : "glob" : p : as) = let (i, _, rest) = options as
                                   in (i, Just p, rest)
options (a : as) = let (i, p, rest) = options as in (i, p, a : rest)
options [] = (Nothing, Nothing, [])

-- The count --iters gives, failing where it is not a positive number.
positive :: String -> Int
positive k = case reads k of
  [(i, "")] | i >= 1 -> i
  _ -> error $ "--iters " ++ k ++ ": not a positive number"

-- Whether the pattern, its * matching any string and its ? any character,
-- matches the whole name.
glob :: String -> String -> Bool
glob ('*' : p) s = any (glob p) (tails s)
glob ('?' : p) (_ : s) = glob p s
glob (c : p) (d : s) = c == d && glob p s
glob p [] = all (== '*') p
glob [] (_ : _) = False
