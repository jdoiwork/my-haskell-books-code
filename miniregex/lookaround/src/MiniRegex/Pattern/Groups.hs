-- ANCHOR: all
-- ANCHOR: header
-- | The groups of a tree: walk it from the left, and count each ( that
--   keeps what it found. That order is the groups' numbers.
-- 木の中のグループ：左からなぞって、見つけたものを覚える ( を数える。
-- その順番が、グループの番号
module MiniRegex.Pattern.Groups
  ( patternGroups
  , branchGroups
  , pieceGroups
  , groupCount
  , groupNames
  ) where
-- ANCHOR_END: header

-- ANCHOR: imports
import Data.List.NonEmpty qualified as NE
import Data.Text (Text)

import MiniRegex.Pattern.Syntax
-- ANCHOR_END: imports

-- ANCHOR: walk
-- 🚶 The groups that keep what they found, in the order of their (.
-- 見つけたものを覚えるグループを、( の順に
patternGroups :: Pattern -> [Capture]
patternGroups (Pattern bs) = concatMap branchGroups (NE.toList bs)

branchGroups :: Branch -> [Capture]
branchGroups (Branch ps) = concatMap pieceGroups ps

pieceGroups :: Piece -> [Capture]
pieceGroups (Anchor _)       = []
pieceGroups KeepOut          = []
pieceGroups (Quantified a _) = atomGroups a

-- A group's own ( comes before the ( inside it. In (?| ... ), the
-- branches share their numbers: as many as the branch with the most.
-- グループ自身の ( は、中の ( より先。(?| ... ) の枝は番号を分け合う：
-- いちばん多い枝の数だけ
atomGroups :: Atom -> [Capture]
atomGroups (Group NonCapturing p) = patternGroups p
atomGroups (Group BranchReset (Pattern bs)) =
  foldr longer [] (map branchGroups (NE.toList bs))
  where
    longer a b = if length a >= length b then a else b
atomGroups (Group c p)            = c : patternGroups p
-- the groups inside an atomic group or a look count, too
-- アトミックグループや「見る」ものの中のグループも数える
atomGroups (Atomic p)             = patternGroups p
atomGroups (Look _ _ p)           = patternGroups p
atomGroups _                      = []
-- ANCHOR_END: walk

-- ANCHOR: names
-- 🔢 How many groups there are.
-- グループがいくつあるか
groupCount :: Pattern -> Int
groupCount = length . patternGroups

-- 📛 The named groups and their numbers: (a)(?<year>b) gives
--    [("year", 2)].
-- 名前付きのグループと、その番号：(a)(?<year>b) なら [("year", 2)]
groupNames :: Pattern -> [(Text, Int)]
groupNames p = [(n, i) | (Named n, i) <- zip (patternGroups p) [1 ..]]
-- ANCHOR_END: names
-- ANCHOR_END: all
