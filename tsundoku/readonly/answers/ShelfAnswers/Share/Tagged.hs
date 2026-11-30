-- ANCHOR: all
{-# LANGUAGE OverloadedRecordDot #-}
-- | Training: let out only the works that wear a tag ("公開"). The window
--   is wrapped in a narrower one; the server and the routes stay as they
--   are.
-- トレーニング：タグ（「公開」）の付いた作品だけを外に出す。窓口を、もっと
-- 狭い窓口で包む。サーバーも道も、そのまま
module ShelfAnswers.Share.Tagged (onlyTagged) where

import Data.Set qualified as Set
import Data.Text (Text)

import Tsundoku.Card (Card (..))
import Tsundoku.Search (Hit (..))
import Tsundoku.Shelf (Glance (..))

-- 🔖 A Glance that sees only the works with this tag. All three of its
--    functions are narrowed: a function left as it was would be a way
--    around.
-- このタグの作品だけが見える Glance。3つの関数を全部狭める：1つでも
-- そのままにすれば、そこが抜け道になる
onlyTagged :: Text -> Glance -> Glance
onlyTagged tag looking = Glance
  { listCards  = filter (tagged . snd) <$> looking.listCards
  , getCard    = \wid -> keep <$> looking.getCard wid
  , searchText = \typed -> do
      found  <- looking.searchText typed
      shared <- map fst . filter (tagged . snd) <$> looking.listCards
      pure (filter (\h -> h.hitWork `elem` shared) <$> found)
  }
  where
    tagged card = tag `Set.member` card.tags
    keep (Just card) | tagged card = Just card
    keep _                         = Nothing
-- ANCHOR_END: all
