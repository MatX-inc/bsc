{-# LANGUAGE DeriveDataTypeable #-}
module SourceMap(
                 SourceFile(..),
                 Segment,
                 registerSegment,
                 FileSegments,
                 registerFiles,
                 segmentOffset,
                 resolveOffset
                ) where

-- The source map gives every piece of source text that is lexed in this
-- run of the compiler its own range of absolute offsets.  A position in
-- that text is then a single offset, and its file, line and column are
-- looked up here when something asks for them.
--
-- Offsets mean nothing outside the run that assigned them, so they are
-- never written to a file.

import Control.Monad(foldM)
import Data.Array.Unboxed(UArray, listArray, bounds, (!))
import Data.IORef(IORef, newIORef, readIORef, atomicModifyIORef')
import qualified Data.Generics as Generic
import qualified Data.IntMap.Strict as IM
import qualified Data.IntSet as IS
import qualified Data.Map as M
import System.IO.Unsafe(unsafePerformIO, unsafeDupablePerformIO)

import ErrorUtil(internalError)
import FStringCompat(FString)

-- A source file and what kind of source it is.  Whether a file belongs to
-- the standard library is a fact about the file, so it is recorded here
-- and not on each position.
data SourceFile = SourceFile {
    sf_name :: !FString,
    sf_is_stdlib :: !Bool   -- compiled with -stdlib-names
} deriving (Generic.Data, Generic.Typeable)

-- A run of text that is lexed as one unit: a whole file, or the part of a
-- file that follows a line directive.
--
-- Lines are numbered from seg_first_line and columns from seg_first_col:
-- the Classic lexer counts columns from 0 and the BSV scanner from 1.  A
-- tab moves to the next tab stop, which both count the same way.
data Segment = Segment {
    seg_base :: !Int,                 -- absolute offset of the first character
    seg_file :: !SourceFile,
    seg_first_line :: !Int,
    seg_first_col :: !Int,
    -- offset within the segment of the start of each line, followed by
    -- the length of the text
    seg_line_starts :: !(UArray Int Int),
    -- offsets within the segment of the tab characters
    seg_tabs :: !IS.IntSet,
    -- indices of the lines whose columns do not identify a character
    -- (a carriage return, vertical tab or form feed resets the column)
    seg_irregular :: !IS.IntSet
}

tabStop :: Int
tabStop = 8

nextTab :: Int -> Int
nextTab c = ((c + tabStop - 1) `div` tabStop) * tabStop

data SourceMap = SourceMap {
    sm_next :: !Int,                  -- the next unused offset
    sm_segments :: !(IM.IntMap Segment)  -- by seg_base
}

{-# NOINLINE sourceMap #-}
sourceMap :: IORef SourceMap
sourceMap = unsafePerformIO $ newIORef (SourceMap 1 IM.empty)

-- Add a segment of text to the source map
registerSegment :: SourceFile -> Int -> Int -> String -> IO Segment
registerSegment sf first_line first_col text =
    let (starts, tabs, irregular, len) = scan 0 0 [0] [] [] text
        nlines = length starts
        arr = listArray (0, nlines) (reverse (len : starts))
        mk base = Segment { seg_base = base,
                            seg_file = sf,
                            seg_first_line = first_line,
                            seg_first_col = first_col,
                            seg_line_starts = arr,
                            seg_tabs = IS.fromDistinctAscList (reverse tabs),
                            seg_irregular = IS.fromList irregular }
    in  len `seq`
        atomicModifyIORef' sourceMap $ \ (SourceMap next segs) ->
            let seg = mk next
            in  -- one offset past the end, for a position at the end
                (SourceMap (next + len + 1) (IM.insert next seg segs), seg)
  where
    -- offset, line index, line starts, tabs and irregular lines so far
    scan :: Int -> Int -> [Int] -> [Int] -> [Int] -> String
         -> ([Int], [Int], [Int], Int)
    scan o _ ss ts is [] = (ss, ts, is, o)
    scan o n ss ts is ('\n':cs) =
        let o' = o + 1 in o' `seq` scan o' (n + 1) (o' : ss) ts is cs
    scan o n ss ts is ('\t':cs) = scan (o + 1) n ss (o : ts) is cs
    scan o n ss ts is ('\r':cs@('\n':_)) = scan (o + 1) n ss ts is cs
    scan o n ss ts is (c:cs)
        | c == '\r' || c == '\v' || c == '\f' = scan (o + 1) n ss ts (n : is) cs
        | otherwise = let o' = o + 1 in o' `seq` scan o' n ss ts is cs

-- The segments that hold whole files, by the file's name and kind
type FileSegments = M.Map (FString, Bool) Segment

-- Add the text of whole files to the source map.  A file that is given
-- twice gets one segment, for its first text.
registerFiles :: Int -> Int -> [(SourceFile, String)] -> IO FileSegments
registerFiles first_line first_col files = foldM add M.empty files
  where add segs (sf, text)
            | M.member key segs = return segs
            | otherwise = do seg <- registerSegment sf first_line first_col text
                             return (M.insert key seg segs)
          where key = (sf_name sf, sf_is_stdlib sf)

-- The absolute offset of the character at a line and column of a segment,
-- if the line and column identify one
segmentOffset :: Segment -> Int -> Int -> Maybe Int
segmentOffset seg line col_in
    | col < 0 || n < 0 || n >= nlines || IS.member n (seg_irregular seg)
        = Nothing
    | otherwise = fmap (seg_base seg +) (go start 0)
  where
    arr = seg_line_starts seg
    (_, nlines) = bounds arr
    n = line - seg_first_line seg
    col = col_in - seg_first_col seg
    start = arr ! n
    end = arr ! (n + 1)
    -- "pos" is the offset of the character at column "c"
    go pos c =
        case IS.lookupGE pos (seg_tabs seg) of
          Just t | t < end ->
              let c_tab = c + (t - pos)
              in  if col <= c_tab
                  then Just (pos + (col - c))
                  else let c' = nextTab (c_tab + 1)
                       in  if col < c' then Nothing else go (t + 1) c'
          _ -> let off = pos + (col - c)
                   -- the end of the text is a position on its last line
                   at_end = n == nlines - 1 && off == end
               in  if off < end || at_end then Just off else Nothing

-- The segment that an absolute offset falls in.  The lookup is done inside
-- the read of the source map, so that the read depends on the offset and is
-- repeated for every lookup.
{-# NOINLINE lookupSegment #-}
lookupSegment :: Int -> Maybe (Int, Segment)
lookupSegment off =
    unsafeDupablePerformIO $ do
        SourceMap _ segs <- readIORef sourceMap
        return $! IM.lookupLE off segs

-- The file, line and column of an absolute offset
resolveOffset :: Int -> (SourceFile, Int, Int)
resolveOffset off =
    case lookupSegment off of
          Nothing -> internalError ("SourceMap.resolveOffset: " ++ show off)
          Just (base, seg) ->
              let arr = seg_line_starts seg
                  (_, nlines) = bounds arr
                  rel = off - base
                  -- the last line that starts at or before "rel"
                  find lo hi
                      | lo >= hi = lo
                      | otherwise =
                          let mid = (lo + hi + 1) `div` 2
                          in  if arr ! mid <= rel then find mid hi
                              else find lo (mid - 1)
                  n = find 0 (nlines - 1)
                  col pos c =
                      case IS.lookupGE pos (seg_tabs seg) of
                        Just t | t < rel -> col (t + 1) (nextTab (c + (t - pos) + 1))
                        _ -> c + (rel - pos)
              in  if rel > arr ! nlines
                  then internalError ("SourceMap.resolveOffset: " ++ show off)
                  else (seg_file seg, seg_first_line seg + n,
                        seg_first_col seg + col (arr ! n) 0)
