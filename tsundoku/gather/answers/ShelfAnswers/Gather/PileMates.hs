-- ANCHOR: all
{-# LANGUAGE OverloadedRecordDot #-}
-- | Training: the club's tsundoku. The works two or more members keep on
--   the pile (not started yet): a book to start together.
-- トレーニング：読書会の積読。2人以上が積んだまま（まだ読み始めていない）の
-- 作品。みんなで読み始めるのに、ちょうどよい本
module ShelfAnswers.Gather.PileMates (pileMates) where

import Data.List (sortOn)
import Data.Ord (Down (..))
import Data.Text (Text)

import Tsundoku.Gather (ClubReader (..), ClubWork (..), together)
import Tsundoku.Share (SharedSummary)

-- 📚 Each work two or more members have piled, with who piled it: the
--    most piled first, then by title.
-- 2人以上が積んだ作品と、積んだ人。多く積まれたものから、同じなら題の順
pileMates :: [(Text, [SharedSummary])] -> [(Text, [Text])]
pileMates shelves = sortOn (\(t, who) -> (Down (length who), t))
  [ (w.title, piled)
  | w <- together shelves
  , let piled = [ r.member | r <- w.readers, r.reading == "Piled" ]
  , length piled >= 2 ]
-- ANCHOR_END: all
