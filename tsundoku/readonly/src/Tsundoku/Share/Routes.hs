-- ANCHOR: all
-- ANCHOR: header
{-# LANGUAGE DataKinds            #-}
{-# LANGUAGE NoFieldSelectors     #-}
{-# LANGUAGE TypeFamilies         #-}
{-# LANGUAGE UndecidableInstances #-}
-- | The window opened to others, as a type: only GET. A route that could
--   change something (POST, PUT, PATCH, DELETE) does not compile here.
-- ほかの人に開く窓口を、型で：GET だけ。何かを変えられる道（POST・PUT・
-- PATCH・DELETE）は、ここではコンパイルが通らない
module Tsundoku.Share.Routes
  ( ShareRoutes (..)
  , ShareApi
  , shareApi
  , ReadOnly
  , readOnly
  ) where

import Data.Kind (Constraint, Type)
import Data.Proxy (Proxy (..))
import Data.Text (Text)
import GHC.Generics (Generic)
import GHC.TypeLits (ErrorMessage (..), TypeError)
import Servant.API

import Tsundoku.Share
-- ANCHOR_END: header

-- ANCHOR: routes
-- 👀 Two routes, both GET: the list, and one work by its key. Whoever
--    asks may say how far they have read (?read=key&read=key, and
--    ?finished), to see the spoilers they have reached.
-- 道は2つで、どちらも GET：一覧と、鍵で選んだ作品1つ。聞く人は、どこまで
-- 読んだかを言える（?read=鍵&read=鍵 と ?finished）。言えば、届いた所の
-- ネタバレが見える
data ShareRoutes mode = ShareRoutes
  { works :: mode :- "works" :> Get '[JSON] [SharedSummary]
  , work  :: mode :- "works" :> Capture "key" Text
                             :> QueryParams "read" Text
                             :> QueryFlag "finished"
                             :> Get '[JSON] SharedWork
  }
  deriving stock Generic

type ShareApi = NamedRoutes ShareRoutes

-- 🏷️ The API, checked to be read-only when this line compiles.
-- API。この行がコンパイルできたら、読むだけだと確かめたことになる
shareApi :: Proxy ShareApi
shareApi = readOnly (Proxy :: Proxy ShareApi)
-- ANCHOR_END: routes

-- ANCHOR: readOnly
-- 🔒 Walk the whole API at compile time. Every route must end in a GET;
--    any other method is a compile error that names it.
-- コンパイルのときに、API の全体を歩く。どの道も GET で終わること。
-- ほかのメソッドなら、その名前を言うコンパイルエラーになる
type ReadOnly :: Type -> Constraint
type family ReadOnly api where
  ReadOnly (a :<|> b)                 = (ReadOnly a, ReadOnly b)
  ReadOnly (piece :> rest)            = ReadOnly rest
  ReadOnly (NamedRoutes routes)       = ReadOnly (ToServantApi routes)
  ReadOnly (Verb 'GET status cts a)   = ()
  ReadOnly (NoContentVerb 'GET)       = ()
  ReadOnly (Verb method status cts a) = Writes method
  ReadOnly (NoContentVerb method)     = Writes method
  ReadOnly api = TypeError
    ( 'Text "This window does not know this kind of route: "
      ':<>: 'ShowType api )

-- 🚫 The error for a method that is not GET.
-- GET でないメソッドのときのエラー
type Writes :: StdMethod -> Constraint
type family Writes method where
  Writes method = TypeError
    ( 'Text "This window only reads, but a route here uses "
      ':<>: 'ShowType method )

-- 🔒 Return the Proxy as it is, once the type says it only reads.
-- 型が「読むだけ」と言えたら、Proxy をそのまま返す
readOnly :: ReadOnly api => Proxy api -> Proxy api
readOnly api = api
-- ANCHOR_END: readOnly
-- ANCHOR_END: all
