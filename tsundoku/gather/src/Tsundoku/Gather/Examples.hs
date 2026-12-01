-- ANCHOR: all
-- ANCHOR: header
{-# LANGUAGE OverloadedRecordDot #-}
-- | A reading circle to try, on four shelves of their own. Each member's
--   cards are made with the core, then put on their shelf through the
--   window, entry by entry by trail (the shelf gives its own numbers).
-- 試すための読書会。4人がそれぞれの本棚を持つ。メンバーのカードは核で作り、
-- 窓口を通して、その人の本棚にしまう。項目は道順で写す（番号は、本棚が
-- 自分で振る）
module Tsundoku.Gather.Examples
  ( clubCards
  , putCard
  , lambdaCards
  , tsCards
  , pythonCards
  , typoDragon
  ) where

import Control.Monad (foldM, forM_, unless, void)
import Data.Maybe (listToMaybe)
import Data.Text (Text)
import Data.Tree (Tree (..))

import Tsundoku.Card
import Tsundoku.Examples
import Tsundoku.Rating (score)
import Tsundoku.Search (trailTo)
import Tsundoku.Shelf
import Tsundoku.Types
-- ANCHOR_END: header

-- ANCHOR: members
-- 🐉 ラムダくん: finished the dragon book, with a spoiler on its last
--    chapter too; liked the two serials.
-- ラムダくん：ドラゴン学を読み終え、最後の章にもネタバレを書いた。連載2つも
-- すき
lambdaCards :: [Card]
lambdaCards =
  [ points 90 (surely (addNote lastWords finishedDragon))
  , points 100 librarianCard
  , points 80 copyistCard
  , filmCard ]
  where
    lastWords = Note (OnEntry (EntryId 8)) "最後は、竜と和解する"
                     (onDay 2026 11 12) True

-- 🟦 TS くん: put the copyist serial on the shelf first (so the dragon
--    book's numbers are not ラムダくん's), and read the dragon book up to
--    chapter 2.
-- TS くん：先に写本係の連載をしまった（だから、ドラゴン学の番号は
-- ラムダくんとちがう）。ドラゴン学は第2章まで読んだ
tsCards :: [Card]
tsCards =
  [ points 100 copyistCard
  , points 80 (newDragon { readLog = dragonLog })
  , points 100 librarianCard ]
  where
    newDragon = surely (applyEvent Start (newCard dragonBook))

-- 🐍 Python くん: typed one heading of the dragon book otherwise, read
--    part 1's first chapter, and liked the librarian serial and the drama.
-- Python くん：ドラゴン学の見出しを1つ、ちがう字で打った。第1部の第1章まで
-- 読み、司書の連載とドラマがすき
pythonCards :: [Card]
pythonCards =
  [ surely (foldM (flip logReading) started (take 2 dragonLog))
  , points 90 librarianCard
  , points 80 detectiveCard ]
  where
    started = surely (applyEvent Start (newCard typoDragon))

-- 🐍 The dragon book, with 第2章 typed as 「住みか」.
-- 第2章を「住みか」と打ったドラゴン学
typoDragon :: Work
typoDragon = dragonBook { contents = Book (map fix dragonToc) }
  where
    fix (Node e kids) = Node e { heading = typo e.heading } (map fix kids)
    typo "第2章 すみかと季節" = "第2章 住みかと季節"
    typo h                   = h

-- 👥 Every member's cards, by name.
-- メンバーごとのカード
clubCards :: [(Text, [Card])]
clubCards =
  [ ("ラムダくん", lambdaCards)
  , ("TS くん",    tsCards)
  , ("Python くん", pythonCards) ]

-- ⭐ The same card, with these points.
-- 同じカードに、この点を付けて
points :: Int -> Card -> Card
points n card = rate (surely (score n)) card
-- ANCHOR_END: members

-- ANCHOR: putCard
-- 📥 Put a card made by the core on a shelf, through the window. The
--    shelf numbers the entries itself, so the log and the notes move to
--    the entries with the same trail.
-- 核で作ったカードを、窓口を通して本棚にしまう。項目の番号は本棚が振るので、
-- ログと感想は、同じ道順の項目へ移す
putCard :: Shelf -> Card -> IO ()
putCard shelf card = do
  wid    <- shelf.works.addWork card.work
  placed <- shelf.works.getCard wid
  let moved i = case placed of
        Just p  -> listToMaybe
          [ e | e <- entryIds p.work.contents
              , trailTo e p.work.contents == trailTo i card.work.contents ]
        Nothing -> Nothing
      onEntry note = case note.target of
        OnWork    -> Just note
        OnEntry i -> (\e -> note { target = OnEntry e }) <$> moved i
  unless (card.reading == Piled) (void (shelf.reading.applyEvent wid Start))
  forM_ card.readLog $ \l ->
    forM_ (moved l.readEntry) $ \e ->
      shelf.reading.logReading wid l { readEntry = e }
  forM_ card.notes $ \n -> forM_ (onEntry n) (shelf.reading.addNote wid)
  forM_ card.rating (shelf.reading.rate wid)
  case card.reading of
    Finished -> void (shelf.reading.applyEvent wid Finish)
    Paused   -> void (shelf.reading.applyEvent wid Stop)
    _        -> pure ()
-- ANCHOR_END: putCard
-- ANCHOR_END: all
