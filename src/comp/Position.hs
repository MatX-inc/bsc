{-# LANGUAGE TypeSynonymInstances, FlexibleInstances, DeriveDataTypeable #-}
module Position(module Position, SourceFile(..)) where

import Data.List(partition)
import qualified Data.Generics as Generic

import Eval(NFData(..))
import PPrint
import PVPrint
import FStringCompat
import PreStrings(fsEmpty)
import FileNameUtil(getRelativeFilePath, remapPath)
import SourceMap(SourceFile(..), resolveOffset)

-- A position has one of two forms.
--
-- PosAbs is an absolute offset in the source map (see SourceMap), which
-- text lexed in this run of the compiler gets.  Its file, line and column
-- are looked up when asked for.
--
-- Position names the file, line and column directly.  Positions read from
-- .bo and .ba files have this form, as do the positions that do not point
-- at a character: no position, the command line, a whole file.  The file
-- is stored unpacked, so this form holds the file's fields inline.
data Position = Position {-# UNPACK #-} !SourceFile !Int !Int
              | PosAbs {-# UNPACK #-} !Int
  deriving (Generic.Data, Generic.Typeable)

-- A position in the form that names its file, line and column
expandPos :: Position -> Position
expandPos (PosAbs off) = case resolveOffset off of
                           (sf, l, c) -> Position sf l c
expandPos p = p

-- A position in a file that is not part of the standard library
mkPosition :: FString -> Int -> Int -> Position
mkPosition f l c = Position (SourceFile f False) l c

mkPositionIn :: SourceFile -> Int -> Int -> Position
mkPositionIn sf l c = Position sf l c

-- The position at an absolute offset in the source map
mkPositionAbs :: Int -> Position
mkPositionAbs off = PosAbs off

-- Apply -remap-path-prefix mappings to the position's file name
-- (used when serializing positions into .bo/.ba files, so that the
-- stored bytes do not depend on the build machine's directory layout)
remapPositionFile :: [(String, String)] -> Position -> Position
remapPositionFile [] p = p
remapPositionFile prefixes p@(Position sf l c) =
    let f = sf_name sf
        f' = mkFString (remapPath prefixes (getFString f))
    in  if f' == f then p else Position (sf { sf_name = f' }) l c
remapPositionFile prefixes p = remapPositionFile prefixes (expandPos p)

-- Positions are compared without looking anything up in the source map.
--
-- Two positions are equal if they have the same form and the same
-- contents.  The kind of a file is not part of a position's identity.  A
-- position of one form is never equal to a position of the other: no text
-- has positions of both forms.
instance Eq Position where
  (Position sf1 l1 c1) == (Position sf2 l2 c2) =
      (sf_name sf1, l1, c1) == (sf_name sf2, l2, c2)
  (PosAbs o1) == (PosAbs o2) = o1 == o2
  _ == _ = False

-- The positions without a file come first, then the absolute positions,
-- then the positions that name a file.  Absolute positions are ordered by
-- offset, which is by file in the order the files were lexed and then by
-- place in the file.  (The empty file name is the least file name, see
-- SpeedyString, so the first and last groups are in this order as well
-- when they are compared with each other.)
instance Ord Position where
  compare (Position sf1 l1 c1) (Position sf2 l2 c2) =
      compare (sf_name sf1, l1, c1) (sf_name sf2, l2, c2)
  compare (PosAbs o1) (PosAbs o2) = compare o1 o2
  compare (PosAbs _) (Position sf _ _) =
      if sf_name sf == fsEmpty then GT else LT
  compare (Position sf _ _) (PosAbs _) =
      if sf_name sf == fsEmpty then LT else GT

class HasPosition a where
    getPosition :: a -> Position

instance Show Position where
    show p = prPosition p

instance NFData Position where
    rnf (Position _ _ _) = ()
    rnf (PosAbs _) = ()

prPosition :: Position -> String
prPosition p@(PosAbs _) = prPosition (expandPos p)
prPosition (Position sf l c) =
    let f = getFString (sf_name sf)
        f' = getRelativeFilePath f
    in
    if l==(-2) && c<0 && f=="" then "Command line" else
    if l<0 && c<0 && f=="" then "Unknown position" else
    let lc = if l<0 then "" else "line " ++ show3 l ++ (if c < 0 then "" else ", column "++show3 c)
        show3 = show --until ((>=3) . length) (' ':) . show
    in        case f of
            "" -> lc
            _ -> show f' ++ (if null lc then "" else ", "++lc)

prPositionConcise :: Position -> String
prPositionConcise p@(PosAbs _) = prPositionConcise (expandPos p)
prPositionConcise (Position sf l c) =
    let f = getFString (sf_name sf)
        f' = getRelativeFilePath f
    in
    if l==(-2) && c<0 && f=="" then "Command line" else
    if l<0 && c<0 && f=="" then "Unknown position" else
    let lc = if l<0 then "" else ":" ++ show3 l ++ (if c < 0 then "" else ":"++show3 c)
        show3 = show --until ((>=3) . length) (' ':) . show
    in        case f of
            "" -> lc
            _ -> f' ++ lc

instance HasPosition Position where
    getPosition p = p

-- #############################################################################
-- #
-- #############################################################################


firstPos :: [Position] -> Position
firstPos ps = case filter (/= noPosition) ps of
              []  -> noPosition
              [p] -> p
              psf -> firstPos2 psf

firstPos2 :: [Position] -> Position
firstPos2 [] = noPosition
firstPos2 ps = case filter isUsefulPosition ps of
              []  -> -- trace("none " ++ (show (length ps)) ++ "\n") $
                     head ps
              [p] -> p
              filtered -> -- trace("first " ++ (show (length filtered)) ++ "\n") $
                          head filtered

-- #############################################################################
-- #
-- #############################################################################

isUsefulPosition :: Position -> Bool
isUsefulPosition pos = not (isPreludePosition pos)


-- if no useful position is found in the list, returns first non-empty pos.
-- takes a default if no non-empty position is found
getMostUsefulPosition :: [Position] -> Position -> Position
getMostUsefulPosition [] dflt = dflt
getMostUsefulPosition xs dflt =
    let nonempty_xs = filter (/= noPosition) xs
        (useful,nonuseful) = partition isUsefulPosition nonempty_xs
    in  case (useful) of
            (p:_) -> p
            [] -> case (nonuseful) of
                      (p:_) -> p
                      _ -> dflt

-- #############################################################################
-- #
-- #############################################################################

isPreludePosition :: Position -> Bool
isPreludePosition (Position sf _ _) = sf_is_stdlib sf
isPreludePosition (PosAbs off) = case resolveOffset off of
                                   (sf, _, _) -> sf_is_stdlib sf

-- #############################################################################
-- #
-- #############################################################################

cmdPosition :: Position
cmdPosition = mkPosition fsEmpty (-2) (-1)

noPosition :: Position
noPosition = mkPosition fsEmpty (-1) (-1)

remPositionFile :: Position -> Position
remPositionFile (Position _ l c) = mkPosition fsEmpty l c
remPositionFile p = remPositionFile (expandPos p)

filePosition :: FString -> Position
filePosition f = mkPosition f (-1) (-1)


initialPosition :: String -> Position
initialPosition f = mkPosition (mkFString f) 1 1

initialPositionIn :: SourceFile -> Position
initialPositionIn sf = mkPositionIn sf 1 1


newPosition :: String -> Int -> Int -> Position
newPosition f l c = mkPosition (mkFString f) l c

newLinePosition :: String -> Int -> Position
newLinePosition f l = mkPosition (mkFString f) l 1


updatePosChar :: Position -> Char -> Position
updatePosChar specialPos@(Position _ _ (-1)) _ = specialPos
updatePosChar (Position file line column) '\n' = Position file (line+1) 1
updatePosChar (Position file line column) '\t' = Position file line (column + 8 - ((column - 1) `mod` 8))
updatePosChar (Position file line column) _ = Position file line (column + 1)
updatePosChar p ch = updatePosChar (expandPos p) ch

isFirstColumn :: Position -> Bool
isFirstColumn pos = (getPositionColumn pos) == 1

-- backspace one column (only works for same-line when column > 1)
updatePosBackspace :: Position -> Position
updatePosBackspace pos@(Position file line column)
    | column > 1 = Position file line (column - 1)
    | otherwise = pos
updatePosBackspace p = updatePosBackspace (expandPos p)


updatePosLineCol :: Position -> Int -> Int -> Position
updatePosLineCol (Position f _ _) newl newc =
        Position f newl newc
updatePosLineCol p newl newc = updatePosLineCol (expandPos p) newl newc

-- The following two change the file's name and keep its kind

updatePosFile :: Position -> FString -> Position
updatePosFile (Position sf l c) newf =
        Position (sf { sf_name = newf }) l c
updatePosFile p newf = updatePosFile (expandPos p) newf

updatePosFileLineCol :: Position -> FString -> Int -> Int -> Position
updatePosFileLineCol (Position sf _ _) newf newl newc =
        Position (sf { sf_name = newf }) newl newc
updatePosFileLineCol p newf newl newc =
        updatePosFileLineCol (expandPos p) newf newl newc

updatePosString :: Position -> String -> Position
updatePosString pos str = foldl updatePosChar pos str

-- returns a pair of positions (pos1, pos2) where
--   pos1 points at the last character of the input string
--   pos2 points at the first character beyond the input string
posAtEndAndAfterString :: Position -> String -> (Position, Position)
posAtEndAndAfterString pos "" = (updatePosBackspace pos, pos)
posAtEndAndAfterString pos [char] = (pos, updatePosChar pos char)
posAtEndAndAfterString pos (char:chars) =
    posAtEndAndAfterString (updatePosChar pos char) chars


getPositionColumn :: Position -> Int
getPositionColumn (Position _ _ c) = c
getPositionColumn p = getPositionColumn (expandPos p)

getPositionLine :: Position -> Int
getPositionLine (Position _ l _) = l
getPositionLine p = getPositionLine (expandPos p)


getPositionFile :: Position -> String
getPositionFile (Position sf _ _) = getFString (sf_name sf)
getPositionFile p = getPositionFile (expandPos p)

instance PPrint Position where
    pPrint _ _ p = text (prPosition p)

instance PVPrint Position where
    pvPrint _ _ p = text (prPosition p)

bestPosition :: Position -> Position -> Position
bestPosition p1 p2 = if p1 == noPosition then p2 else p1

instance (HasPosition a) => HasPosition (Maybe a) where
    getPosition (Just x) = getPosition x
    getPosition Nothing = noPosition

instance (HasPosition a, HasPosition b) => HasPosition (Either a b) where
    getPosition (Right x) = getPosition x
    getPosition (Left x) = getPosition x

instance (HasPosition a) => HasPosition [a] where
    getPosition [] = noPosition
    getPosition (x:xs) = getPosition x `bestPosition` getPosition xs

instance (HasPosition a, HasPosition b) => HasPosition (a, b) where
    getPosition (x, y) = getPosition x `bestPosition` getPosition y

instance (HasPosition a, HasPosition b, HasPosition c) => HasPosition (a, b, c) where
    getPosition (x, y, z) = getPosition x `bestPosition` getPosition y `bestPosition` getPosition z

instance (HasPosition a, HasPosition b, HasPosition c, HasPosition d) => HasPosition (a, b, c, d) where
    getPosition (x, y, z, w) = getPosition x `bestPosition` getPosition y `bestPosition` getPosition z `bestPosition` getPosition w

instance HasPosition String where
    getPosition x = noPosition
