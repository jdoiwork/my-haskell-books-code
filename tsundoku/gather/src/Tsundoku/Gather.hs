-- ANCHOR: all
-- ANCHOR: header
{-# LANGUAGE DeriveAnyClass        #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE NoFieldSelectors      #-}
{-# LANGUAGE OverloadedRecordDot   #-}
-- | Gathering many shelves into one, all pure: the works everyone keeps,
--   matched by their keys; a reading circle on one work, its entries
--   matched by their trails; and works that the same people liked. What
--   came back from each shelf is given; asking them is Tsundoku.Gather.Ask.
-- いくつもの本棚を1つに集める。全部が純粋：みんながしまっている作品を
-- 鍵でそろえる。1つの作品の読書会では、項目を道順でそろえる。同じ人たちが
-- すきだった作品。本棚から届いたものは渡される。聞きに行くのは
-- Tsundoku.Gather.Ask
module Tsundoku.Gather
  ( -- * What the club sees / 読書会が見るもの
    Missing (..)
  , ClubReader (..)
  , ClubWork (..)
  , Club (..)
  , Standing (..)
  , ClubNote (..)
  , Unmatched (..)
  , Meeting (..)
  , Alike (..)
    -- * Gathering / 集める
  , together
  , Outline
  , outlineOf
  , align
  , doneKeys
  , standings
  , meetingPoint
  , toAsk
  , meeting
  , fans
  , alsoLiked
  ) where

-- lists, maps, sets, text
-- リスト、辞書、集合、文字列
import Data.List (sortOn)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (listToMaybe)
import Data.Ord (Down (..))
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import GHC.Generics (Generic)

import Data.Aeson (FromJSON, ToJSON)

import Tsundoku.Review (jaccard)
import Tsundoku.Share
-- ANCHOR_END: header

-- ANCHOR: clubShapes
-- 🙅 A member whose shelf did not answer, and why.
-- 本棚が答えなかったメンバーと、その理由
data Missing = Missing { member :: Text, why :: Text }
  deriving stock (Show, Eq, Generic)
  deriving anyclass (ToJSON, FromJSON)

-- 👤 One member's line about a work: how far, and how many points.
-- ある作品についての、メンバー1人の行：どこまでと、何点か
data ClubReader = ClubReader
  { member  :: Text
  , reading :: Text
  , percent :: Maybe Int
  , rating  :: Maybe Int
  }
  deriving stock (Show, Eq, Generic)
  deriving anyclass (ToJSON, FromJSON)

-- 📚 A work, with everyone who keeps it.
-- 作品1つと、それをしまっているみんな
data ClubWork = ClubWork
  { key     :: Text
  , title   :: Text
  , creator :: Text
  , readers :: [ClubReader]
  }
  deriving stock (Show, Eq, Generic)
  deriving anyclass (ToJSON, FromJSON)

-- 🏛️ The whole club: how many shelves were asked, who answered, who did
--    not (and why), and the works.
-- 読書会の全体：いくつの本棚に聞いて、だれが答え、だれが答えなかったか
-- （と、その理由）、それに作品
data Club = Club
  { asked   :: Int
  , arrived :: [Text]
  , missing :: [Missing]
  , works   :: [ClubWork]
  }
  deriving stock (Show, Eq, Generic)
  deriving anyclass (ToJSON, FromJSON)
-- ANCHOR_END: clubShapes

-- ANCHOR: together
-- 🤝 The works of every shelf that answered, matched by their keys: the
--    works most of us keep first, then by title. The title and creator
--    are the first reader's (the key says they are the same book).
-- 答えた本棚の作品を、鍵でそろえる。しまっている人の多い作品から、同じなら
-- 題の順。題と作者は、最初の人のもの（鍵が、同じ本だと言っている）
together :: [(Text, [SharedSummary])] -> [ClubWork]
together shelves =
  sortOn (\w -> (Down (length w.readers), w.title)) (Map.elems byKey)
  where
    byKey = Map.fromListWith (flip joinWork)
      [ (s.key, ClubWork s.key s.title s.creator [readerOf who s])
      | (who, summaries) <- shelves, s <- summaries ]
    joinWork a b = a { readers = a.readers ++ b.readers }
    readerOf who s = ClubReader
      { member = who, reading = s.reading, percent = s.percent
      , rating = s.rating }
-- ANCHOR_END: together

-- ANCHOR: outline
-- 🌳 A table, flat, from the top: each entry's key and trail.
-- 平らにした目次。上から順に、項目の鍵と道順
type Outline = [(Text, [Text])]

outlineOf :: SharedWork -> Outline
outlineOf w = concatMap (walk []) w.toc
  where
    walk above e =
      let here = above ++ [e.heading]
      in  (e.key, here) : concatMap (walk here) e.children

-- 🔑 The keys of the entries one has read.
-- 読んだ項目の鍵
doneKeys :: SharedWork -> Set Text
doneKeys w = Set.fromList (concatMap walk w.toc)
  where
    walk e = [ e.key | e.done ] ++ concatMap walk e.children
-- ANCHOR_END: outline

-- ANCHOR: align
-- 📐 The entries on every table, in the order of the first member's
--    table; and the entries only some have, with who has them. The rule
--    for tables that disagree: an entry counts if everyone has it (by its
--    trail). One member's own fix of a heading puts that entry, under
--    both names, in the second list: it is shown, not lost.
-- みんなの目次にある項目を、最初のメンバーの目次の順で。それと、一部の人
-- だけにある項目と、それを持つ人。目次が食いちがうときの決まり：みんなが
-- 持つ項目（道順で）だけを数える。だれかが見出しを直していれば、その項目は
-- 両方の名前で2つ目のリストに入る。捨てずに、見せる
align :: [(Text, SharedWork)] -> (Outline, [Unmatched])
align works = (common, others)
  where
    outlines = [ (who, outlineOf w) | (who, w) <- works ]
    holders  = Map.fromListWith (flip (++))
      [ (k, [who]) | (who, o) <- outlines, (k, _) <- o ]
    everyone = length works
    allHave k = maybe False ((== everyone) . length) (Map.lookup k holders)
    common = case outlines of
      []           -> []
      (_, o) : _   -> [ e | e@(k, _) <- o, allHave k ]
    others = firstSeen
      [ Unmatched { trail = t, holders = Map.findWithDefault [] k holders }
      | (_, o) <- outlines, (k, t) <- o, not (allHave k) ]
    firstSeen = go Set.empty
      where
        go _    []       = []
        go seen (u : us)
          | u.trail `Set.member` seen = go seen us
          | otherwise                 = u : go (Set.insert u.trail seen) us
-- ANCHOR_END: align

-- ANCHOR: meetingShapes
-- 📍 Where one member is: their percent, and the last entry of the
--    common table they have read without a gap from the top.
-- メンバー1人がどこにいるか：百分率と、みんなの目次の頭から、すき間なく
-- 読んだところの最後の項目
data Standing = Standing
  { member  :: Text
  , percent :: Maybe Int
  , through :: Maybe [Text]
  }
  deriving stock (Show, Eq, Generic)
  deriving anyclass (ToJSON, FromJSON)

-- 📝 A note of a member, as the one who asks may read it.
-- メンバーの感想を、聞いた人が読める形で
data ClubNote = ClubNote { member :: Text, note :: SharedNote }
  deriving stock (Show, Eq, Generic)
  deriving anyclass (ToJSON, FromJSON)

-- 🧩 An entry that is not on every table, and who has it.
-- みんなの目次にはない項目と、それを持つ人
data Unmatched = Unmatched { trail :: [Text], holders :: [Text] }
  deriving stock (Show, Eq, Generic)
  deriving anyclass (ToJSON, FromJSON)

-- 🗓️ A reading circle on one work.
-- 1つの作品の読書会
data Meeting = Meeting
  { key          :: Text
  , title        :: Text
  , asked        :: Int
  , missing      :: [Missing]
  , standings    :: [Standing]
  , meetingPoint :: Maybe [Text]
  , notes        :: [ClubNote]
  , unmatched    :: [Unmatched]
  }
  deriving stock (Show, Eq, Generic)
  deriving anyclass (ToJSON, FromJSON)
-- ANCHOR_END: meetingShapes

-- ANCHOR: standings
-- 🏃 How many entries of the outline, from the top, are in the set.
-- 目次の頭から、いくつの項目が、集合に入っているか
runOf :: Outline -> Set Text -> [(Text, [Text])]
runOf common done = takeWhile ((`Set.member` done) . fst) common

lastTrail :: [(Text, [Text])] -> Maybe [Text]
lastTrail run = snd <$> listToMaybe (reverse run)

-- 🏃 Everyone's place on the common table.
-- みんなの目次の上で、それぞれがどこにいるか
standings :: Outline -> [(Text, SharedWork)] -> [Standing]
standings common works =
  [ Standing { member  = who
             , percent = w.summary.percent
             , through = lastTrail (runOf common (doneKeys w)) }
  | (who, w) <- works ]

-- 📍 Up to where everyone has read, without a gap from the top: the
--    entries all of them have read. Nothing if someone has not read even
--    the first entry, or nobody answered.
-- みんなが、頭からすき間なく読んだところまで：全員が読んだ項目で。だれかが
-- 最初の項目も読んでいないか、だれも答えなかったら Nothing
meetingPoint :: Outline -> [(Text, SharedWork)] -> Maybe [Text]
meetingPoint _      []    = Nothing
meetingPoint common works = lastTrail (runOf common everyone)
  where
    everyone = foldr1 Set.intersection [ doneKeys w | (_, w) <- works ]
-- ANCHOR_END: standings

-- ANCHOR: toAsk
-- 🙋 What the one who asks says they have read, for each veiled note of
--    a writer: the keys of the entries they have read that a veiled note
--    is on, and whether they finished the work. Nothing: there is no
--    veiled note they have reached, so no need to ask again.
-- 書いた人の覆った感想ごとに、聞く人が「読んだ」と言うもの：覆った感想の
-- 付いた項目のうち、聞く人が読んだものの鍵と、読み終えたかどうか。
-- Nothing なら、届いた覆いはないので、聞き直さなくてよい
toAsk :: SharedWork -> SharedWork -> Maybe ([Text], Bool)
toAsk reader writer
  | null keys && not wholeOpens = Nothing
  | otherwise                   = Just (keys, finished)
  where
    finished   = reader.summary.reading == "Finished"
    done       = doneKeys reader
    veiled     = [ t | VeiledNote t <- writer.notes ]
    keys       = [ k | t <- veiled, not (null t)
                     , let k = entryKey t, k `Set.member` done ]
    wholeOpens = finished && any null veiled

-- 🗓️ The meeting, from the works that came back (each member's notes as
--    the one who asked may read them).
-- 届いた作品から、読書会を（どのメンバーの感想も、聞いた人が読める形で）
meeting :: Text -> Int -> [Missing] -> [(Text, SharedWork)] -> Meeting
meeting wanted asked missing works = Meeting
  { key          = wanted
  , title        = maybe "" (\(_, w) -> w.summary.title) (listToMaybe works)
  , asked        = asked
  , missing      = missing
  , standings    = standings common works
  , meetingPoint = meetingPoint common works
  , notes        = [ ClubNote who n | (who, w) <- works, n <- w.notes ]
  , unmatched    = others
  }
  where
    (common, others) = align works
-- ANCHOR_END: toAsk

-- ANCHOR: alike
-- 💞 Another work, and how much the same people liked both.
-- ほかの作品と、同じ人たちが両方をどれだけすきだったか
data Alike = Alike
  { key     :: Text
  , title   :: Text
  , both    :: Int        -- liked both / 両方がすき
  , oneOf   :: Int        -- liked one or the other / どちらかがすき
  , percent :: Int        -- both / either
  }
  deriving stock (Show, Eq, Generic)
  deriving anyclass (ToJSON, FromJSON)

-- 💞 For each work, the members who gave it 80 points (★4) or more.
-- 作品ごとに、80 点（★4）以上を付けたメンバー
fans :: [(Text, [SharedSummary])] -> Map Text (Set Text)
fans shelves = Map.fromListWith Set.union
  [ (s.key, Set.singleton who)
  | (who, summaries) <- shelves, s <- summaries
  , maybe False (>= 80) s.rating ]

-- 💞 "Those who liked this also liked": the tag sets of the review site
--    (jaccard), with sets of people instead. A pair liked by fewer than
--    `atLeast` people in common is left out: two strangers' tastes are
--    not a pattern yet.
-- 「これがすきな人は、これも」：レビューサイトのタグの集合（jaccard）を、
-- 人の集合に取り替えたもの。両方がすきな人が atLeast 人より少ない組は
-- 外す。2人の好みは、まだ傾向とは言えない
alsoLiked :: Int -> Text -> [(Text, [SharedSummary])] -> [Alike]
alsoLiked atLeast wanted shelves = case Map.lookup wanted liked of
  Nothing   -> []
  Just mine -> sortOn (\a -> (Down a.percent, Down a.both, a.title))
    [ Alike { key = k, title = titleOf k, both = shared
            , oneOf = Set.size (Set.union mine theirs)
            , percent = percentOf (jaccard mine theirs) }
    | (k, theirs) <- Map.toList liked, k /= wanted
    , let shared = Set.size (Set.intersection mine theirs)
    , shared >= atLeast ]
  where
    liked     = fans shelves
    titles    = Map.fromList
      [ (s.key, s.title) | (_, ss) <- shelves, s <- ss ]
    titleOf k = Map.findWithDefault "" k titles
    -- halves go up (round would go to the even one)
    -- ちょうど半分は切り上げ（round は偶数のほうへ丸める）
    percentOf r = floor (r * 100 + 1 / 2)
-- ANCHOR_END: alike
-- ANCHOR_END: all
