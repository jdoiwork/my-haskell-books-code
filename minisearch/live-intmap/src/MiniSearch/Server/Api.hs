-- ANCHOR: head
-- ANCHOR: all
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DuplicateRecordFields #-}
-- | The search engine as a JSON Web API.
-- 検索エンジンを、JSON の Web API にする。
module MiniSearch.Server.Api
  ( SearchApi
  , HitView (..)
  , SearchResponse (..)
  , DocumentView (..)
  , Message (..)
  , app
  ) where

import Control.Monad.IO.Class (liftIO)
import Data.Aeson (FromJSON, ToJSON, encode, object, (.=))
import qualified MiniSearch.Types.DocMap as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import GHC.Generics (Generic)
import Servant

import MiniSearch.Engine.Search (searchTokens)
import MiniSearch.Server.Live
import MiniSearch.Server.Query
import MiniSearch.Text.Snippet (snippet)
import MiniSearch.Types
-- ANCHOR_END: head

-- ANCHOR: views
-- ANCHOR: hitView
-- 🎯 One hit, as the client sees it.
-- クライアントから見た、ヒットひとつ
data HitView = HitView
  { hitId   :: Text
  , title   :: Text
  , score   :: Double
  , excerpt :: Text
  }
  deriving stock    (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON)
-- ANCHOR_END: hitView

-- 📦 The answer to a search.
-- 検索への答え
data SearchResponse = SearchResponse
  { query :: Text
  , total :: Int        -- all the matches / 当たった数の全部
  , hits  :: [HitView]  -- up to the limit / 件数の上限まで
  }
  deriving stock    (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON)

-- ANCHOR: documentView
-- 📄 One document.
-- 文書ひとつ
data DocumentView = DocumentView
  { documentId :: Text
  , title      :: Text
  , body       :: Text
  }
  deriving stock    (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON)
-- ANCHOR_END: documentView

-- ANCHOR: message
-- 📣 A short message.
-- 短いメッセージ
newtype Message = Message { message :: Text }
  deriving stock    (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON)
-- ANCHOR_END: message
-- ANCHOR_END: views

-- ANCHOR: api
-- 🗺️ GET  /search?q=dragon+fire&limit=5
--    GET  /docs/{id}
--    POST /reindex  (202 Accepted, or 409 if already running)
type SearchApi =
       "search" :> QueryParam "q" Text :> QueryParam "limit" Int
         :> Get '[JSON] SearchResponse
  :<|> "docs" :> Capture "id" Text :> Get '[JSON] DocumentView
  :<|> "reindex" :> PostAccepted '[JSON] Message
-- ANCHOR_END: api

-- ANCHOR: server
-- 🏰 The handlers, in the same order as the API type.
-- API の型と同じ順のハンドラー
server :: Live -> Server SearchApi
server live = searchHandler :<|> documentHandler :<|> reindexHandler
  where
    searchHandler mq mlimit =
      case (,) <$> parseSearchQuery (fromMaybe "" mq)
               <*> parseLimit mlimit of
        Left err -> failWith err400 (renderQueryError err)
        Right (q, lim) -> do
          -- Take the index of this moment, then search it.
          -- いまこの瞬間のインデックスを取って、それを引く
          index <- liftIO (currentIndex live)
          let found = searchTokens index (queryTokens q)
              shown = take (limitValue lim) found
          pure (SearchResponse (queryText q) (length found)
                               (map (toView index (queryTokens q)) shown))

    -- ANCHOR: docHandler
    documentHandler n = do
      index <- liftIO (currentIndex live)
      -- Text that is not 16 hex digits is no id: also 404.
      -- 16進の16文字でなければ、番号ではない：これも 404
      let found = do
            i <- docIdFromText n
            Map.lookup i (indexDocs index)
      case found of
        -- 「その番号の文書はありません」
        Nothing  -> failWith err404 "no such document"
        Just doc -> pure (DocumentView n (docTitle doc) (docBody doc))
    -- ANCHOR_END: docHandler

    reindexHandler = do
      started <- liftIO (startReindex live)
      if started
        -- 「作り直しを始めました」
        then pure (Message "reindexing started")
        -- 「もう作り直しの最中です」
        else failWith err409 "reindexing is already running"

    -- ANCHOR: toView
    toView index tokens h =
      let body' = maybe "" docBody (Map.lookup (hitDoc h) (indexDocs index))
      in HitView (docIdText (hitDoc h)) (hitTitle h) (hitScore h)
                 (snippet 5 tokens body')
    -- ANCHOR_END: toView
-- ANCHOR_END: server

-- ANCHOR: app
-- 🚫 Stop with an HTTP error, and a JSON body {"message": "..."}.
-- HTTP のエラーで止める。中身は JSON の {"message": "..."}
failWith :: ServerError -> Text -> Handler a
failWith err message =
  throwError err
    { errBody    = encode (object ["message" .= message])
    , errHeaders = [("Content-Type", "application/json")]
    }

-- 🌐 The Web application.
-- Web アプリ
app :: Live -> Application
app live = serve (Proxy @SearchApi) (server live)
-- ANCHOR_END: app
-- ANCHOR_END: all
