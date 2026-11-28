-- ANCHOR: all
-- | The broker as a TCP server. The pure core lives in a TVar; every
--   connection has a reader, a writer, and its consumers.
-- TCP サーバーとしてのブローカー。純粋な核は TVar の中。
-- つながりごとに、読む係・書く係・受け手たちがいる
module MiniMq.Net.Server
  ( Env (..)
  , newEnv
  , step
  , await
  , Reply (..)
  , answer
  , serveClient
  , withScope
  , listenOn
  , acceptLoop
  , withServer
  ) where

import Control.Concurrent (forkIO, killThread)
import Control.Concurrent.Async (async, cancel, concurrently_)
import Control.Concurrent.STM
import Control.Exception (bracket, finally, mask)
import Control.Monad (forever)
import Data.IORef
import qualified Data.Text as T
import Network.Socket hiding (bind)
import qualified Network.Socket as Socket

import MiniMq.Core.Broker
import MiniMq.Net.Protocol
import MiniMq.Net.Wire
import MiniMq.Types

-- ANCHOR: env
-- 🎒 What the server carries: the whole broker, in one TVar.
-- サーバーが持ち回るもの：ブローカー全体を、TVar に1つ
newtype Env = Env { brokerVar :: TVar Broker }

newEnv :: IO Env
newEnv = Env <$> newTVarIO emptyBroker
-- ANCHOR_END: env

-- ANCHOR: step
-- ⚛️ Run one step of the pure core on the shared broker. If the core
--    says no, throw the error: the whole transaction is undone.
-- 純粋な核の一歩を、みんなのブローカーで動かす。核が「だめ」と言ったら、
-- エラーを投げる。取引は丸ごと、なかったことになる
step :: TVar Broker -> (Broker -> Either BrokerError (a, Broker)) -> STM a
step var core = do
  broker <- readTVar var
  case core broker of
    Left err             -> throwSTM err
    -- Work out the new broker before it goes in ($!).
    -- 新しいブローカーを計算してから入れる（$!）
    Right (a, broker') -> a <$ (writeTVar var $! broker')

-- ⏳ The same, but "nothing yet" means: sleep until the broker changes,
--    and try again. That is all `retry` does.
-- 同じだが、「まだ何もない」なら、ブローカーが変わるまで眠って、
-- やり直す。retry がしてくれるのは、それだけ
await :: TVar Broker -> (Broker -> Either BrokerError (Maybe a, Broker))
      -> STM a
await var core = step var core >>= maybe retry pure
-- ANCHOR_END: step

-- ANCHOR: answer
-- 📬 Three kinds of reply: say something, stay quiet (ACK and friends,
--    when all is well, just like AMQP), or welcome a new consumer.
-- 返事は3種類：何か言う、黙っている（ACK などは、まちがいがなければ
-- 何も言わない。AMQP と同じ）、新しい受け手を迎える
data Reply
  = Say Response
  | Quiet
  | Joined ConsumerId QueueName Int

-- 📬 Answer one request, in one transaction. `mine` are this line's
--    consumers: an answer may only settle a letter one of them holds.
-- 頼みごとに1つ答える。1つの取引で。mine は、このつながりの受け手たち。
-- 返事で片付けられるのは、その誰かが持っている手紙だけ
answer :: TVar Broker -> [ConsumerId] -> Request -> STM Reply
answer var mine request = attempt `catchSTM` (pure . Say . refuse)
  where
    attempt = case request of
      DeclareQueue q how    -> Say Ok <$ modifyTVar' var (declareQueue q how)
      DeclareExchange e how -> Say Ok <$ modifyTVar' var
                                            (declareExchange e how)
      Bind e key q          -> Say Ok <$ change (bind e key q)
      Publish e m           -> Say . sent <$> step var (publish e m)
      Consume q limit       -> (\who -> Joined who q limit)
                                 <$> step var (subscribe q)
      Settle how number     -> Quiet <$ change (settle mine how number)
    change core = step var (fmap ((),) . core)
    sent (Routed qs) = RoutedTo (length qs)
    sent Unroutable  = NoRoute

refuse :: BrokerError -> Response
refuse err = Refused $ case err of
  NoSuchQueue (QueueName q)       -> "no such queue: " <> q
  NoSuchExchange (ExchangeName e) -> "no such exchange: " <> e
  UnknownTag (Tag n)              -> "unknown tag: " <> T.pack (show n)
-- ANCHOR_END: answer

-- ANCHOR: consumer
-- 📤 A consumer: take the next letter and put it in the outbox, in one
--    transaction. When it already holds `limit` letters, `takeNext` says
--    "nothing", so `await` sleeps until an ACK frees a place.
-- 受け手：次の手紙を取って送り箱へ。1つの取引で。もう limit 通
-- 持っていたら、takeNext が「何もない」と言うので、await は ACK で
-- 空きができるまで眠る
consumer :: TVar Broker -> ConsumerId -> Int -> QueueName -> Outbox
         -> IO ()
consumer var who limit q outbox = forever $ atomically $ do
  delivery <- await var (takeNext who limit q)
  post outbox (Deliver delivery)
-- ANCHOR_END: consumer

-- ANCHOR: serve
-- 📦 The outbox: what to say, and at the very end, `Nothing` ("that is
--    all"). Only the writer takes from it.
-- 送り箱：言うことと、いちばん最後に Nothing（「これでおしまい」）。
-- 取り出すのは、書き係だけ
type Outbox = TQueue (Maybe Response)

post :: Outbox -> Response -> STM ()
post outbox = writeTQueue outbox . Just

-- 🧑‍💻 One connection. When the client hangs up, first its consumers
--    stop; the writer says what is left; then every letter they held
--    without an answer goes back.
-- 1つのつながり。クライアントが切ったら、まず受け手たちが止まり、
-- 書き係が残りを言い終える。そのあとで、返事をしないまま持っていた
-- 手紙が、全部戻る
serveClient :: Env -> Conn -> IO ()
serveClient (Env var) conn = do
  mine <- newIORef []
  serve mine `finally` giveBack mine
  where
    giveBack mine = do
      ids <- readIORef mine
      atomically (modifyTVar' var (\broker -> foldr abandon broker ids))
    serve mine = do
      outbox <- newTQueueIO
      let tell = atomically . post outbox
          readLoop spawn = receive conn >>= \case
            Got request -> do
              ids   <- readIORef mine       -- only this reader writes it
              reply <- atomically (answer var ids request)
              carryOut spawn reply
              readLoop spawn
            Garbled bad -> tell (Refused ("cannot read: " <> bad))
            Closed      -> pure ()
          -- Do what the broker's reply asks for.
          -- ブローカーの答えが頼むことをする
          carryOut spawn reply = case reply of
            Say response -> tell response
            Quiet        -> pure ()
            Joined who q limit -> do
              tell Ok
              modifyIORef mine (who :)
              spawn (consumer var who limit q outbox)
          writeLoop = atomically (readTQueue outbox) >>= \case
            Just response -> send conn response >> writeLoop
            Nothing       -> pure ()                  -- that is all
          reader = do
            withScope readLoop            -- the consumers stop here
            atomically (writeTQueue outbox Nothing)   -- the last words
      concurrently_ reader writeLoop

-- 🧵 Threads started inside stop when the scope ends, however it ends.
--    Starting one and writing it down happen under `mask`, so no
--    exception can slip in between; the job itself runs unmasked.
-- 中で始めたスレッドは、範囲が終わると（どう終わっても）止まる。
-- 始めることと書き留めることは mask の中でするので、そのあいだに
-- 例外は割りこめない。仕事そのものは、mask を外して動く
withScope :: ((IO () -> IO ()) -> IO a) -> IO a
withScope body =
  bracket (newIORef []) (\started -> readIORef started >>= mapM_ cancel) $
    \started -> body $ \job -> mask $ \restore -> do
      thread <- async (restore job)
      modifyIORef started (thread :)
-- ANCHOR_END: serve

-- ANCHOR: listen
-- 👂 Listen on 127.0.0.1, and give every client its own thread.
-- 127.0.0.1 で待ち受け、クライアントごとにスレッドを1つ
listenOn :: PortNumber -> IO Socket
listenOn port = do
  sock <- socket AF_INET Stream defaultProtocol
  setSocketOption sock ReuseAddr 1
  Socket.bind sock (SockAddrInet port (tupleToHostAddress (127, 0, 0, 1)))
  listen sock 64
  pure sock

acceptLoop :: Env -> Socket -> IO ()
acceptLoop env server = forever $ mask $ \restore -> do
  -- From accept to the finally, nothing can stop us (mask), so the
  -- client's socket is always closed. Only serving can be stopped.
  -- accept から finally を付けるまでは止められない（mask）ので、
  -- 客のソケットは必ず閉じる。止めてよいのは、相手をするところだけ
  (client, _) <- accept server
  let serve = newConn client >>= serveClient env
  forkIO (restore serve `finally` close client)

-- 🧪 For tests: a server on a free port, stopped when the test ends.
-- テスト用：空いているポートで動き、テストが終わると止まるサーバー
withServer :: (PortNumber -> IO a) -> IO a
withServer action = do
  env <- newEnv
  bracket (listenOn 0) close $ \server -> do
    port <- socketPort server
    bracket (forkIO (acceptLoop env server)) killThread $ \_ ->
      action port
-- ANCHOR_END: listen
-- ANCHOR_END: all
