-- ANCHOR: all
-- ANCHOR: header
{-# LANGUAGE OverloadedRecordDot #-}
-- | The gathering server: every route asks the members' read-only
--   windows at once, and puts what came back together with the pure
--   functions of Tsundoku.Gather. It keeps no shelf of its own.
-- 集めるサーバー：どの道も、メンバーの読むだけの窓口に一度に聞き、届いた
-- ものを Tsundoku.Gather の純粋な関数でまとめる。自分の本棚は持たない
module Tsundoku.Gather.Server
  ( Gatherer (..)
  , gatherApp
  , gatherServer
  , meetOn
  ) where

import Control.Monad.IO.Class (liftIO)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Network.HTTP.Client (Manager)

import Servant
import Servant.Server.Generic (AsServer)

import Tsundoku.Api.Server (servantProblems)
import Tsundoku.Gather
import Tsundoku.Gather.Ask
import Tsundoku.Gather.Routes
import Tsundoku.Share.Client (shareClient)
import Tsundoku.Share.Routes (ShareRoutes (..))
-- ANCHOR_END: header

-- ANCHOR: gatherer
-- 🧺 What the server needs: the members, a connection manager to share,
--    and how long to wait for each shelf (microseconds).
-- サーバーに要るもの：メンバー、使い回す接続の管理役、本棚ごとに待つ時間
-- （マイクロ秒）
data Gatherer = Gatherer
  { members :: [Member]
  , manager :: Manager
  , limit   :: Int
  }

gatherApp :: Gatherer -> Application
gatherApp g = serveWithContext gatherApi (servantProblems :. EmptyContext)
                               (gatherServer g)
-- ANCHOR_END: gatherer

-- ANCHOR: server
-- 🏛️ Each route: ask everyone, then put it together.
-- どの道も：みんなに聞いて、まとめる
gatherServer :: Gatherer -> GatherRoutes AsServer
gatherServer g = GatherRoutes
  { club  = liftIO $ do
      replies <- askAll g.manager g.limit g.members (const shareClient.works)
      pure Club { asked   = length g.members
                , arrived = map fst (arrivedOnes replies)
                , missing = missingOnes replies
                , works   = together (arrivedOnes replies) }
  , meet  = \wanted viewer -> liftIO (meetOn g wanted viewer)
  , alike = \wanted -> liftIO $ do
      replies <- askAll g.manager g.limit g.members (const shareClient.works)
      pure (alsoLiked 2 wanted (arrivedOnes replies))
  }
-- ANCHOR_END: server

-- ANCHOR: meetOn
-- 🗓️ One work's meeting. First ask everyone as a stranger (every spoiler
--    veiled). If a member asks to see it as themselves, ask again only
--    the shelves with veiled notes that member has reached, saying the
--    keys of those entries. A shelf that does not answer the second time
--    keeps its first, veiled answer.
-- 1つの作品の読書会。はじめは、何も言わない人としてみんなに聞く（ネタバレは
-- 全部覆う）。メンバーが自分の目で見たいと言えば、その人が届いた覆いを
-- 持つ本棚にだけ、その項目の鍵を言って、もう一度聞く。2回目に答えなかった
-- 本棚は、1回目の覆った答えのまま
meetOn :: Gatherer -> Text -> Maybe Text -> IO Meeting
meetOn g wanted viewer = do
  first <- askAll g.manager g.limit g.members
             (\_ -> shareClient.work wanted [] False)
  let works   = arrivedOnes first
      missing = missingOnes first
      asked   = length g.members
  case viewer >>= (`lookup` works) of
    Nothing   -> pure (meeting wanted asked missing works)
    Just mine -> do
      let plans = Map.fromList
            [ (who, plan) | (who, w) <- works, Just plan <- [toAsk mine w] ]
          again = [ m | m <- g.members, m.name `Map.member` plans ]
          ask m = let (keys, finished) = plans Map.! m.name
                  in  shareClient.work wanted keys finished
      second <- askAll g.manager g.limit again ask
      let opened = Map.fromList (arrivedOnes second)
          seen   = [ (who, Map.findWithDefault w who opened)
                   | (who, w) <- works ]
      pure (meeting wanted asked missing seen)
-- ANCHOR_END: meetOn
-- ANCHOR_END: all
