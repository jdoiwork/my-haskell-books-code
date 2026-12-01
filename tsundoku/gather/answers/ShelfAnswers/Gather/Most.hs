-- ANCHOR: all
{-# LANGUAGE OverloadedRecordDot #-}
-- | Training: another rule for tables that disagree. An entry counts if
--   more than half of the members have it; the order is the table of the
--   member who has the most of those entries.
-- トレーニング：目次が食いちがうときの、もう1つの決まり。半分より多い
-- メンバーが持つ項目を数える。並びは、そういう項目をいちばん多く持つ
-- メンバーの目次の順
module ShelfAnswers.Gather.Most (alignByMost) where

import Data.List (sortOn)
import Data.Map.Strict qualified as Map
import Data.Ord (Down (..))
import Data.Text (Text)

import Tsundoku.Gather (Outline, outlineOf)
import Tsundoku.Share (SharedWork)

-- 🗳️ The entries most of the members have, in one member's order.
-- 半分より多いメンバーが持つ項目を、メンバー1人の目次の順で
alignByMost :: [(Text, SharedWork)] -> Outline
alignByMost works = case sortOn (Down . length) kept of
  best : _ -> best
  []       -> []
  where
    outlines = [ outlineOf w | (_, w) <- works ]
    counts   = Map.fromListWith (+)
      [ (k, 1 :: Int) | o <- outlines, (k, _) <- o ]
    most k   = 2 * Map.findWithDefault 0 k counts > length works
    kept     = [ [ e | e@(k, _) <- o, most k ] | o <- outlines ]
-- ANCHOR_END: all
