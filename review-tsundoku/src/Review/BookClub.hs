-- ANCHOR: all
-- ANCHOR: head
{-# LANGUAGE OverloadedRecordDot #-}
-- | The review of Part 12: a reading circle. Several people read the same
--   book on their own shelves, and meet to talk. Who is where? Whose notes
--   may I read without spoilers? Up to where can we all talk today?
--   Everything comes from the cards (the core) of the tsundoku package.
--   Each shelf numbers its entries itself, so entries are matched by
--   their trails, never by their numbers.
-- 第12部のふりかえり：読書会。何人かが、同じ本を自分の本棚で読み、集まって
-- 話す。だれがどこまで？ だれの感想なら、ネタバレなしに読める？ 今日は、
-- どこまでの話をしてよい？ 全部、tsundoku のカード（核）から出す。項目の
-- 番号は本棚ごとに振られるので、項目は番号ではなく、道順で突き合わせる
module Review.BookClub
  ( Member (..)
  , progressLines
  , trailsRead
  , seenBy
  , ahead
  , meetingPoint
  , fromShelfAt
  , sampleClub
  ) where

import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Tree (Tree (..))
import Graphics.Text.Width (safeWcswidth)

import Tsundoku.Card (Card (..), addNote)
import Tsundoku.Examples (dragonCard, finishedDragon, onDay, surely)
import Tsundoku.Progress (finishedIn)
import Tsundoku.Progress.Bar (cardSummary)
import Tsundoku.Review (Seen (..))
import Tsundoku.Review qualified as Core
import Tsundoku.Search (trailTo)
import Tsundoku.Tui.View (padTo)
import Tsundoku.Types
-- ANCHOR_END: head

-- ANCHOR: member
-- 👥 One person of the circle, with their own card of the same book, from
--    their own shelf (so its entries may have other numbers).
-- 読書会の1人。同じ本の、その人のカードを持つ。カードは、その人の本棚の
-- もの（だから、項目の番号はちがうかもしれない）
data Member = Member
  { name :: Text
  , card :: Card
  }

-- 📊 Where everyone is: a name, then the bar of their own card. Names
--    are padded by their width on the screen (padTo counts a full-width
--    letter as two) to the longest name and two more, so the bars line
--    up however long a name is.
-- みんながどこまで：名前と、その人のカードのバー。名前は画面の幅で、
-- いちばん長い名前の2桁先まで詰める（padTo は全角の文字を2桁と数える）。
-- 名前がどんなに長くても、バーがそろう
progressLines :: [Member] -> [Text]
progressLines members =
  [ padTo width m.name <> fromMaybe "（進み具合なし）" (cardSummary 10 m.card)
  | m <- members ]
  where
    width = 2 + maximum (0 : map nameWidth members)
    nameWidth m = safeWcswidth (T.unpack m.name)
-- ANCHOR_END: member

-- ANCHOR: trails
-- 🧭 Every entry of a card, from the top, with its trail (the headings
--    from the top down to it).
-- カードの項目の全部を、上から順に、道順（上からその項目までの見出し）と
-- 一緒に
entriesOf :: Card -> [(EntryId, [Text])]
entriesOf c =
  [ (e, trailTo e c.work.contents) | e <- entryIds c.work.contents ]

-- 🧭 The trails of the entries one has read: what can be compared with
--    another shelf's card.
-- 読んだ項目の道順：ほかの本棚のカードと、くらべられるもの
trailsRead :: Card -> Set [Text]
trailsRead c =
  Set.fromList [ t | (e, t) <- entriesOf c, e `Set.member` done ]
  where
    done = finishedIn c.readLog
-- ANCHOR_END: trails

-- ANCHOR: seenBy
-- 👀 The notes of the writer, as the reader may see them now. The core's
--    seenBy says what someone sees, given whether they finished and the
--    entries they read; the reader's entries are found on the writer's
--    card by their trails.
-- 書いた人の感想を、読む人がいま見てよい形で。核の seenBy は、読み終えたか
-- と読んだ項目から、見えるものを言う。読む人の読んだ項目は、道順で、書いた
-- 人のカードの上に見つける
seenBy :: Card -> Card -> [Seen]
seenBy reader writer =
  Core.seenBy (reader.reading == Finished) onWriter writer
  where
    mine     = trailsRead reader
    onWriter = Set.fromList
      [ e | (e, t) <- entriesOf writer, t `Set.member` mine ]
-- ANCHOR_END: seenBy

-- ANCHOR: ahead
-- 🏃 The entries one has read and the other has not yet, in the order of
--    the first one's table: what the first should not talk about yet.
-- 一方が読んで、もう一方がまだの項目。前の人の目次の順で。前の人が、まだ
-- 話してはいけないところ
ahead :: Card -> Card -> [Text]
ahead front back =
  [ last t | (_, t) <- entriesOf front, not (null t)
           , t `Set.member` mine, not (t `Set.member` theirs) ]
  where
    mine   = trailsRead front
    theirs = trailsRead back
-- ANCHOR_END: ahead

-- ANCHOR: meetingPoint
-- 📍 Up to where everyone has read, without a gap: the last entry of the
--    longest beginning of the first member's table that all members have
--    read (by trail). Nothing if someone has not read even the first
--    entry.
-- みんなが、すき間なく読んだところまで：最初のメンバーの目次の頭からの、
-- 全員が（道順で）読んだいちばん長い部分の、最後の項目。だれかが最初の
-- 項目も読んでいなければ Nothing
meetingPoint :: [Member] -> Maybe Text
meetingPoint members = case members of
  []    -> Nothing
  m : _ -> case reverse (takeWhile everyone (entriesOf m.card)) of
    (_, t@(_ : _)) : _ -> Just (last t)
    _                  -> Nothing
  where
    everyone (_, t) = all (\x -> t `Set.member` trailsRead x.card) members
-- ANCHOR_END: meetingPoint

-- ANCHOR: sampleClub
-- 🔢 The same card, as a shelf that numbers its entries from n would
--    keep it: the table, the log, the notes, and the ratings move along.
-- 同じカードを、項目に n から番号を振る本棚がしまったら：目次、ログ、
-- 感想、評価が一緒にずれる
fromShelfAt :: Int -> Card -> Card
fromShelfAt n c = c
  { work         = w { contents = shifted w.contents }
  , readLog      = [ l { readEntry = move l.readEntry } | l <- c.readLog ]
  , notes        = [ x { target = moveT x.target } | x <- c.notes ]
  , entryRatings = Map.mapKeys move c.entryRatings }
  where
    w = c.work
    k = n - 1
    move (EntryId i) = EntryId (i + k)
    moveT OnWork      = OnWork
    moveT (OnEntry e) = OnEntry (move e)
    shifted what = case what of
      Book   t -> Book   (map tree t)
      Serial t -> Serial (map tree t)
      Series t -> Series (map tree t)
      other    -> other
    tree :: Tree (Entry u) -> Tree (Entry u)
    tree (Node e kids) = Node e { entryId = move e.entryId } (map tree kids)

-- 📚 A small circle on the dragon book. ラムダくん has finished it and
--    wrote a spoiler on the last chapter; TS くん has read up to entry 5,
--    on a shelf of his own that numbers the book from 45.
-- ドラゴン学の小さな読書会。ラムダくんは読み終えて、最後の章にネタバレを
-- 書いた。TS くんは5つ目の項目まで読んだ。TS くんの本棚は、この本に 45 から
-- 番号を振っている
sampleClub :: [Member]
sampleClub =
  [ Member "ラムダくん" lambda
  , Member "TS くん"   (fromShelfAt 45 dragonCard) ]
  where
    lambda = surely $ addNote
      (Note (OnEntry (EntryId 8)) "最後は、竜と和解する"
            (onDay 2026 11 12) True)
      finishedDragon
-- ANCHOR_END: sampleClub
-- ANCHOR_END: all
