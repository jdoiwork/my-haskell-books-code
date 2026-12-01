-- ANCHOR: all
-- | Training: say no to a request that says it read too many entries.
--   A reader names at most as many keys as a table can have (500).
-- トレーニング：読んだ項目をあまりに多く言う要求は断る。読む人が挙げる鍵は、
-- 目次が持てる数（500）まで
module ShelfAnswers.Share.KeyLimit (keyLimit) where

import Data.Aeson (encode)
import Network.HTTP.Types (hContentType, queryToQueryText, status400)
import Network.Wai

import Tsundoku.Api.Json (Problem (..))
import Tsundoku.Toc.Check (maxItems)

-- 🚧 More "read" keys than a table can have: 400, before any handler.
-- 目次が持てるより多い "read" の鍵は、ハンドラーより前に 400 で断る
keyLimit :: Middleware
keyLimit app request reply
  | length keys > maxItems = reply (responseLBS status400 json (encode why))
  | otherwise              = app request reply
  where
    keys = [ () | ("read", _) <- queryToQueryText (queryString request) ]
    json = [(hContentType, "application/json;charset=utf-8")]
    why  = Problem
      { mistake  = "too-many-keys"
      , messages = ["読んだ項目の鍵は、500 個までです"]
      }
-- ANCHOR_END: all
