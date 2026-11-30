-- ANCHOR: all
-- ANCHOR: header
{-# LANGUAGE OverloadedRecordDot #-}
-- | The server of the window opened to others. It is given a Glance (the
--   window that can only look), not the Shelf: there is no function in
--   its hands that could change the shelf.
-- ほかの人に開く窓口のサーバー。もらうのは Glance（見るだけの窓口）で、
-- Shelf ではない。本棚を変えられる関数は、そもそも手の中にない
module Tsundoku.Share.Server
  ( shareApp
  , shareServer
  ) where

import Control.Monad.IO.Class (liftIO)
import Data.Set qualified as Set
import Data.Text (Text)

import Servant
import Servant.Server.Generic (AsServer)

import Tsundoku.Api.Json (Problem (..))
import Tsundoku.Api.Server (problemError, servantProblems)
import Tsundoku.Share
import Tsundoku.Share.Routes
import Tsundoku.Shelf (Glance (..))
-- ANCHOR_END: header

-- ANCHOR: app
-- 🌐 The window for others as a WAI application. servant says no to a
--    method it has no route for (405), in the same shape as the API.
-- ほかの人のための窓口を、WAI のアプリに。道のないメソッドには、servant が
-- 断る（405）。断り方は API と同じ形
shareApp :: ShareRules -> Glance -> Application
shareApp rules looking =
  serveWithContext shareApi (servantProblems :. EmptyContext)
                   (shareServer rules looking)
-- ANCHOR_END: app

-- ANCHOR: server
-- 👀 Each route only looks: listCards, then the one place that makes
--    what goes out (shareSummary, shareWork).
-- どの道も見るだけ：listCards をして、出ていくものを作るただ1つの場所
-- （shareSummary・shareWork）に渡す
shareServer :: ShareRules -> Glance -> ShareRoutes AsServer
shareServer rules looking = ShareRoutes
  { works = map (shareSummary . snd) <$> liftIO looking.listCards
  , work  = \wanted readSoFar finished -> do
      cards <- liftIO looking.listCards
      case findShared wanted cards of
        Nothing   -> throwError (problemError err404 noSuchWork)
        Just card ->
          let reader = Reader { finished = finished
                              , readKeys = Set.fromList readSoFar }
          in  pure (shareWork rules reader card)
  }
  where
    noSuchWork = Problem
      { mistake  = "no-such-work"
      , messages = ["この鍵の作品は、本棚にありません" :: Text]
      }
-- ANCHOR_END: server

-- ANCHOR_END: all
