module LinForm (
    LinForm(..),
    zeroLF,
    constLF,
    atomLF,
    addLF,
    subLF,
    negateLF,
    scaleLF,
    isConstLF,
    asConstLF,
    termsLF,
    constPartLF,
    mapAtomsLF,
    normMaxMin
) where

import qualified Data.List as L
import qualified Data.Map.Strict as M
import ErrorUtil (internalError)

-- Canonical linear combination of symbolic atoms with integer coefficients
-- plus an integer constant offset: sum (coeff_i * atom_i) + const_offset.
-- Invariant: the map never stores zero coefficients.
data LinForm a = LinForm !(M.Map a Integer) !Integer
    deriving (Eq, Ord, Show)

cleanMap :: M.Map a Integer -> M.Map a Integer
cleanMap = M.filter (/= 0)

zeroLF :: LinForm a
zeroLF = LinForm M.empty 0

constLF :: Integer -> LinForm a
constLF c = LinForm M.empty c

atomLF :: a -> LinForm a
atomLF a = LinForm (M.singleton a 1) 0

addLF :: Ord a => LinForm a -> LinForm a -> LinForm a
addLF (LinForm m1 c1) (LinForm m2 c2) =
    LinForm (cleanMap (M.unionWith (+) m1 m2)) (c1 + c2)

subLF :: Ord a => LinForm a -> LinForm a -> LinForm a
subLF (LinForm m1 c1) (LinForm m2 c2) =
    LinForm (cleanMap (M.unionWith (+) m1 (M.map negate m2))) (c1 - c2)

negateLF :: LinForm a -> LinForm a
negateLF (LinForm m c) = LinForm (M.map negate m) (negate c)

scaleLF :: Integer -> LinForm a -> LinForm a
scaleLF 0 _ = zeroLF
scaleLF 1 lf = lf
scaleLF k (LinForm m c) = LinForm (cleanMap (M.map (* k) m)) (k * c)

isConstLF :: LinForm a -> Bool
isConstLF (LinForm m _) = M.null m

asConstLF :: LinForm a -> Maybe Integer
asConstLF (LinForm m c)
    | M.null m  = Just c
    | otherwise = Nothing

termsLF :: LinForm a -> [(a, Integer)]
termsLF (LinForm m _) = M.toAscList m

constPartLF :: LinForm a -> Integer
constPartLF (LinForm _ c) = c

mapAtomsLF :: Ord b => (a -> LinForm b) -> LinForm a -> LinForm b
mapAtomsLF f (LinForm m c) =
    M.foldlWithKey'
        (\acc a k -> addLF acc (scaleLF k (f a)))
        (constLF c)
        m

-- Normalize an associative, commutative, idempotent max (isMax = True) or
-- min (isMax = False) application over terms that decompose into linear forms:
--   1. Flatten nested applications of the same operator.
--   2. Group terms by their non-constant linear part: among terms that differ
--      only by an additive constant (including constant terms, whose linear
--      part is empty), keep only the dominant one (greatest constant for max,
--      least constant for min). This handles constant folding, idempotence
--      (max(a, max(a, b)) -> max(a, b)), and constant-offset dominance
--      (max(a, a + k) -> a + k when k >= 0, a when k < 0).
--   3. Sort surviving terms deterministically with `cmp` and rebuild
--      left-associated with `combine`.
normMaxMin :: Ord atom
           => Bool                       -- True for max, False for min
           -> (a -> [a])                 -- flatten nested same-op nodes
           -> (a -> LinForm atom)        -- linear decomposition of a term
           -> (a -> a -> Ordering)       -- deterministic term ordering
           -> (a -> a -> a)              -- raw binary constructor (non-recursive)
           -> a -> a -> a
normMaxMin isMax flatten toLF cmp combine x y =
    let items = flatten x ++ flatten y
        pick old@(cOld, _) new@(cNew, _)
            | isMax     = if cNew > cOld then new else old
            | otherwise = if cNew < cOld then new else old
        insertItem acc item =
            let LinForm m c = toLF item
            in  M.insertWith (flip pick) m (c, item) acc
        grouped = L.foldl' insertItem M.empty items
        survivors = L.sortBy cmp (map snd (M.elems grouped))
    in  case survivors of
          []     -> internalError "LinForm.normMaxMin: empty survivor list"
          (t:ts) -> L.foldl' combine t ts
