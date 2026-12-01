-- ANCHOR: all
-- ANCHOR: header
{-# LANGUAGE DeriveAnyClass        #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE NoFieldSelectors      #-}
{-# LANGUAGE OverloadedRecordDot   #-}
-- | What the shelf shows to others: the shapes that leave this machine,
--   and the one place that makes them. Nothing goes out unless it is
--   written here. No numbers of the shelf: works and entries go by keys
--   made from what they are (their title and creator, their trail), so
--   another shelf can find the same ones.
-- 本棚がほかの人に見せるもの：このマシンから出ていく形と、それを作る
-- ただ1つの場所。ここに書いていないものは、外に出ない。本棚の番号は
-- 出さない。作品と項目は、中身から作る鍵（題と作者、道順）で呼ぶので、
-- ほかの本棚でも同じものを見つけられる
module Tsundoku.Share
  ( -- * What goes out / 出ていくもの
    SharedSummary (..)
  , SharedWork (..)
  , SharedEntry (..)
  , SharedNote (..)
    -- * Keys / 鍵
  , shareKey
  , entryKey
  , squash
    -- * The rules / 決まり
  , ShareRules (..)
  , showNothing
  , shownNames
  , Reader (..)
  , stranger
    -- * Making them / 作る
  , shareSummary
  , shareWork
  , findShared
  ) where

-- maps, sets, text, trees, and characters
-- 辞書、集合、文字列、木、文字
import Data.Char (isSpace)
import Data.List (find)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time.Format.ISO8601 (iso8601Show)
import Data.Tree (Tree (..))
import GHC.Generics (Generic)
import Numeric (showHex)

import Data.Aeson (FromJSON, ToJSON)

import Tsundoku.Api.Json (ProgressNumbers (..), WorkSummary (..), summaryOf)
import Tsundoku.Card (Card (..))
import Tsundoku.Custom (showValue)
import Tsundoku.Mcp.Toc (fnv1a)
import Tsundoku.Progress (finishedIn)
import Tsundoku.Review (Seen (..), seenBy)
import Tsundoku.Search (trailTo)
import Tsundoku.Shelf.Rows (toPlain)
import Tsundoku.Types
-- ANCHOR_END: header

-- ANCHOR: shapes
-- 📇 A work in the list: what it is, and how far I am. No number of the
--    shelf: the key is made from the title and the creator.
-- 一覧の中の作品：何の作品で、どこまで読んだか。本棚の番号はない。鍵は
-- 題と作者から作る
data SharedSummary = SharedSummary
  { key      :: Text               -- shareKey / 作品の鍵
  , title    :: Text
  , creator  :: Text
  , kind     :: Text               -- "book", "serial", "series", ...
  , reading  :: Text               -- "Piled", "Reading", ...
  , rating   :: Maybe Int          -- 0..100
  , percent  :: Maybe Int          -- none: a film or a game / 映画・ゲーム
  }
  deriving stock (Show, Eq, Generic)
  deriving anyclass (ToJSON, FromJSON)

-- 🗂️ One work, for someone else: its table, the notes they may read,
--    and only the attributes I chose to show.
-- 作品1つを、ほかの人に：目次、読んでよい感想、見せると決めた属性だけ
data SharedWork = SharedWork
  { summary :: SharedSummary
  , toc     :: [SharedEntry]
  , notes   :: [SharedNote]
  , attrs   :: Map Text Text
  }
  deriving stock (Show, Eq, Generic)
  deriving anyclass (ToJSON, FromJSON)

-- 🌳 An entry of the table. Its key is made from its trail (the headings
--    from the top down to it), not from the number the shelf gave it.
-- 目次の1項目。鍵は、道順（上からその項目までの見出し）から作る。
-- 本棚が振った番号からではない
data SharedEntry = SharedEntry
  { key      :: Text               -- entryKey of the trail / 道順の鍵
  , heading  :: Text
  , size     :: Int
  , done     :: Bool
  , children :: [SharedEntry]
  }
  deriving stock (Show, Eq, Generic)
  deriving anyclass (ToJSON, FromJSON)

-- 📝 A note as someone else may read it. A veiled note has no body: a
--    spoiler the reader has not reached never leaves the shelf. The
--    trail says where it was written ([]: about the whole work).
-- ほかの人が読める形の感想。覆った感想は本文を持たない：読む人がまだ
-- 届いていないネタバレは、本棚の外に出ない。trail は書いた場所
-- （[] は作品全体）
data SharedNote
  = OpenNote
      { trail     :: [Text]
      , body      :: Text
      , writtenAt :: Text
      , spoiler   :: Bool
      }
  | VeiledNote
      { trail     :: [Text]
      }
  deriving stock (Show, Eq, Generic)
  deriving anyclass (ToJSON, FromJSON)
-- ANCHOR_END: shapes

-- ANCHOR: keys
-- 🔑 The key of a work: its title and creator, squashed (no spaces, any
--    case), through FNV-1a. Two shelves that keep the same book give it
--    the same key, whatever numbers they gave it, and however its table
--    was fixed.
-- 作品の鍵：題と作者を押しつぶして（空白なし、大文字・小文字を問わない）、
-- FNV-1a に通したもの。同じ本をしまった2つの本棚は、どんな番号を振って
-- いても、目次をどう直していても、同じ鍵を付ける
shareKey :: Work -> Text
shareKey w = hex (fnv1a (squash w.title <> "\n" <> squash w.creator))

-- 🔑 The key of an entry: its trail, squashed the same way.
-- 項目の鍵：道順を、同じように押しつぶしたもの
entryKey :: [Text] -> Text
entryKey trail = hex (fnv1a (T.intercalate "\n" (map squash trail)))

-- 🫓 Without spaces (a full-width one too), in one case:
--    "竜田 翼" and "竜田　翼" and "竜田翼" are the same.
-- 空白（全角も）を除き、大文字・小文字をそろえる：
-- 「竜田 翼」「竜田　翼」「竜田翼」は同じ
squash :: Text -> Text
squash = T.toCaseFold . T.filter (not . isSpace)

-- 16 hexadecimal digits / 16 けたの16進数
hex :: Integral a => a -> Text
hex n = T.justifyRight 16 '0' (T.pack (showHex n ""))
-- ANCHOR_END: keys

-- ANCHOR: rules
-- 📜 What the owner lets out besides the work itself: the names of the
--    attributes and states to show. None, unless named.
-- 作品そのもののほかに、持ち主が外に出してよいとしたもの：見せる属性と
-- 状態の名前。名前を挙げなければ、何も出さない
newtype ShareRules = ShareRules { shown :: Set Text }
  deriving stock (Show, Eq)

showNothing :: ShareRules
showNothing = ShareRules Set.empty

-- 📖 The names from a setting like "推し度, 形, 連載の状態".
-- 「推し度, 形, 連載の状態」のような設定から、名前を
shownNames :: Text -> ShareRules
shownNames setting = ShareRules (Set.fromList
  [ name | part <- T.split (`elem` [',', '、']) setting
         , let name = T.strip part, not (T.null name) ])

-- 👤 Who is reading, as they say it: whether they finished the work,
--    and the keys of the entries they have read.
-- 読む人が言う、自分のこと：読み終えたかどうかと、読んだ項目の鍵
data Reader = Reader
  { finished :: Bool
  , readKeys :: Set Text
  }
  deriving stock (Show, Eq)

-- 👤 Someone who says nothing: has read nothing.
-- 何も言わない人：何も読んでいない
stranger :: Reader
stranger = Reader { finished = False, readKeys = Set.empty }
-- ANCHOR_END: rules

-- ANCHOR: shareSummary
-- 📇 A card as it shows in the list. Made from the API's summary, but
--    the number of the shelf is dropped.
-- 一覧に出るカード。API の要約から作るが、本棚の番号は落とす
shareSummary :: Card -> SharedSummary
shareSummary card = SharedSummary
  { key     = shareKey card.work
  , title   = s.title
  , creator = s.creator
  , kind    = s.kind
  , reading = s.reading
  , rating  = s.rating
  , percent = (.percent) <$> s.progress
  }
  where
    s = summaryOf (WorkId 0, card)
-- ANCHOR_END: shareSummary

-- ANCHOR: shareWork
-- 🚪 The only way a card leaves the shelf. The notes go through the
--    core's spoiler rule (seenBy), for the reader as they say they are;
--    the attributes and states, through the owner's rules.
-- カードが本棚から出ていく、ただ1つの道。感想は、読む人の言うとおりの
-- その人として、核のネタバレの決まり（seenBy）を通す。属性と状態は、
-- 持ち主の決まりを通す
shareWork :: ShareRules -> Reader -> Card -> SharedWork
shareWork rules reader card = SharedWork
  { summary = shareSummary card
  , toc     = map (sharedEntry [] done) plainToc
  , notes   = map veil (seenBy reader.finished readIds card)
  , attrs   = Map.restrictKeys (Map.map showValue card.attrs
                                  <> card.states) rules.shown
  }
  where
    (_, _, plainToc) = toPlain card.work.contents
    done             = finishedIn card.readLog
    readIds          = Set.fromList
      [ e | e <- entryIds card.work.contents
          , let k = entryKey (trailTo e card.work.contents)
          , k `Set.member` reader.readKeys ]
    trailOf OnWork      = []
    trailOf (OnEntry e) = trailTo e card.work.contents
    veil (Shown note)   = OpenNote
      { trail     = trailOf note.target
      , body      = note.body
      , writtenAt = T.pack (iso8601Show note.writtenAt)
      , spoiler   = note.spoiler
      }
    veil (Hidden target) = VeiledNote { trail = trailOf target }

-- 🌳 An entry, with the trail down to it made into its key.
-- 項目を。そこまでの道順を鍵にして
sharedEntry :: [Text] -> Set EntryId -> Tree (Entry Int) -> SharedEntry
sharedEntry above done (Node e kids) = SharedEntry
  { key      = entryKey here
  , heading  = e.heading
  , size     = e.size
  , done     = e.entryId `Set.member` done
  , children = map (sharedEntry here done) kids
  }
  where
    here = above ++ [e.heading]
-- ANCHOR_END: shareWork

-- ANCHOR: findShared
-- 🔎 The card with this key. If the shelf keeps the same work twice,
--    the first one.
-- この鍵のカード。同じ作品を2つしまっていたら、先のほう
findShared :: Text -> [(WorkId, Card)] -> Maybe Card
findShared wanted cards =
  snd <$> find (\(_, c) -> shareKey c.work == wanted) cards
-- ANCHOR_END: findShared
-- ANCHOR_END: all
