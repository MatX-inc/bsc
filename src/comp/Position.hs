{-# LANGUAGE TypeSynonymInstances, FlexibleInstances, DeriveDataTypeable #-}
module Position where

import Data.List(partition)
import qualified Data.Generics as Generic

import Eval(NFData(..))
import PPrint
import PVPrint
import FStringCompat
import PreStrings(fsEmpty)
import FileNameUtil(getRelativeFilePath, remapPath)

-- A source file and what kind of source it is.  Whether a file belongs to
-- the standard library is a fact about the file, so it is recorded here
-- and not on each position.
data SourceFile = SourceFile {
    sf_name :: !FString,
    sf_is_stdlib :: !Bool   -- compiled with -stdlib-names
} deriving (Generic.Data, Generic.Typeable)

-- The file is stored unpacked: a Position holds the file's fields inline
-- and needs no separate SourceFile object
data Position = Position {
    pos_file :: {-# UNPACK #-} !SourceFile,
    pos_line :: !Int,
    pos_column :: !Int
} deriving (Generic.Data, Generic.Typeable)

-- A position in a file that is not part of the standard library
mkPosition :: FString -> Int -> Int -> Position
mkPosition f l c = Position (SourceFile f False) l c

mkPositionIn :: SourceFile -> Int -> Int -> Position
mkPositionIn sf l c = Position sf l c

-- Apply -remap-path-prefix mappings to the position's file name
-- (used when serializing positions into .bo/.ba files, so that the
-- stored bytes do not depend on the build machine's directory layout)
remapPositionFile :: [(String, String)] -> Position -> Position
remapPositionFile [] p = p
remapPositionFile prefixes p@(Position sf l c) =
    let f = sf_name sf
        f' = mkFString (remapPath prefixes (getFString f))
    in  if f' == f then p else Position (sf { sf_name = f' }) l c

-- Positions are compared by file name, line and column; the kind of the
-- file is not part of a position's identity
instance Eq Position where
  (Position sf1 l1 c1) == (Position sf2 l2 c2) =
      (sf_name sf1, l1, c1) == (sf_name sf2, l2, c2)

instance Ord Position where
  compare (Position sf1 l1 c1) (Position sf2 l2 c2) =
      compare (sf_name sf1, l1, c1) (sf_name sf2, l2, c2)

class HasPosition a where
    getPosition :: a -> Position

instance Show Position where
    show p = prPosition p

instance NFData Position where
    rnf (Position _ _ _) = ()

prPosition :: Position -> String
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
isPreludePosition pos = sf_is_stdlib (pos_file pos)

-- #############################################################################
-- #
-- #############################################################################

cmdPosition :: Position
cmdPosition = mkPosition fsEmpty (-2) (-1)

noPosition :: Position
noPosition = mkPosition fsEmpty (-1) (-1)

remPositionFile :: Position -> Position
remPositionFile (Position _ l c) = mkPosition fsEmpty l c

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

isFirstColumn :: Position -> Bool
isFirstColumn pos = (getPositionColumn pos) == 1

-- backspace one column (only works for same-line when column > 1)
updatePosBackspace :: Position -> Position
updatePosBackspace pos@(Position file line column)
    | column > 1 = Position file line (column - 1)
    | otherwise = pos


updatePosLineCol :: Position -> Int -> Int -> Position
updatePosLineCol (Position f _ _) newl newc =
        Position f newl newc

-- The following two change the file's name and keep its kind

updatePosFile :: Position -> FString -> Position
updatePosFile (Position sf l c) newf =
        Position (sf { sf_name = newf }) l c

updatePosFileLineCol :: Position -> FString -> Int -> Int -> Position
updatePosFileLineCol (Position sf _ _) newf newl newc =
        Position (sf { sf_name = newf }) newl newc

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

getPositionLine :: Position -> Int
getPositionLine (Position _ l _) = l


getPositionFile :: Position -> String
getPositionFile (Position sf _ _) = getFString (sf_name sf)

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
