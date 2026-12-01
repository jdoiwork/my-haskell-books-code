-- ANCHOR: all
-- ANCHOR: header
{-# LANGUAGE OverloadedRecordDot #-}
-- | Asking the members' shelves: who they are (a file of names and
--   URLs), and asking all of them at once, each with its own time limit.
--   A shelf that is slow or down becomes a Reply that says so; it never
--   stops the others, nor the answer.
-- メンバーの本棚に聞く：だれか（名前と URL のファイル）と、全員に一度に、
-- 1人ずつ時間を区切って聞くこと。遅い本棚、止まっている本棚は、そう言う
-- Reply になる。ほかの人も、答えも、止めない
module Tsundoku.Gather.Ask
  ( Member (..)
  , readMembers
  , Reply (..)
  , askAll
  , arrivedOnes
  , missingOnes
  ) where

-- concurrency, time limits, and text
-- 並行、時間切れ、文字列
import Control.Concurrent.Async (mapConcurrently)
import Data.List (nub)
import Data.Text (Text)
import Data.Text qualified as T
import System.Timeout (timeout)

-- HTTP and servant's client
-- HTTP と servant のクライアント
import Network.HTTP.Client (Manager)
import Network.HTTP.Types (statusCode)
import Servant.Client

import Tsundoku.Gather (Missing (..))
-- ANCHOR_END: header

-- ANCHOR: members
-- 👥 A member of the club: a name, and the URL of their read-only window.
-- 読書会のメンバー：名前と、その人の読むだけの窓口の URL
data Member = Member
  { name :: Text
  , url  :: BaseUrl
  }
  deriving stock (Show, Eq)

-- 📖 The members from a file, one a line: a name, then the URL last
--    ("TS くん http://192.168.1.12:8090"). A name may have spaces. Empty
--    lines and lines from # are skipped. Every line that cannot be read
--    is said, with its number; so is a name written twice.
-- ファイルからメンバーを。1行に1人：名前と、最後に URL
-- （「TS くん http://192.168.1.12:8090」）。名前には空白があってよい。空の
-- 行と # からの行は飛ばす。読めない行は全部、行の番号と一緒に言う。同じ
-- 名前が2回あっても言う
readMembers :: Text -> Either [Text] [Member]
readMembers text = case (problems, twice) of
  ([], []) -> Right members
  _        -> Left (problems ++ map ("同じ名前が2回あります：" <>) twice)
  where
    numbered = zip [1 :: Int ..] (T.lines text)
    wanted   = [ (n, T.strip l) | (n, l) <- numbered
                               , not (T.null (T.strip l))
                               , not ("#" `T.isPrefixOf` T.strip l) ]
    parsed   = [ (n, memberOf l) | (n, l) <- wanted ]
    members  = [ m | (_, Right m) <- parsed ]
    problems = [ T.pack (show n) <> " 行目：" <> why
               | (n, Left why) <- parsed ]
    names    = map (.name) members
    twice    = nub [ x | (i, x) <- zip [0 :: Int ..] names
                       , x `elem` take i names ]
    memberOf line = case T.words line of
      ws@(_ : _ : _) ->
        let who = T.unwords (init ws)
        in  case parseBaseUrl (T.unpack (last ws)) of
              Just u  -> Right Member { name = who, url = u }
              Nothing -> Left ("URL が読めません：" <> last ws)
      _ -> Left "名前と URL が要ります"
-- ANCHOR_END: members

-- ANCHOR: reply
-- 📬 What came back from one shelf: the answer, or that it was too slow,
--    or that it failed (and why).
-- 本棚1つから返ってきたもの：答えか、遅すぎたか、失敗したか（と、その理由）
data Reply a = Arrived a | TooSlow | Failed Text
  deriving stock (Show, Eq)
-- ANCHOR_END: reply

-- ANCHOR: askAll
-- 📮 Ask every member at once (one thread each), each with the same time
--    limit in microseconds. The answer is ready when the slowest one has
--    answered or run out of time: never later than the limit, however
--    many there are.
-- 全員に一度に聞く（1人に1つのスレッド）。どの人にも、同じ時間の区切り
-- （マイクロ秒）。答えがそろうのは、いちばん遅い人が答えたか、時間切れに
-- なったとき。何人いても、区切りより遅くはならない
askAll :: Manager -> Int -> [Member] -> (Member -> ClientM a)
       -> IO [(Member, Reply a)]
askAll manager limit members ask = mapConcurrently one members
  where
    one m = do
      answer <- timeout limit (runClientM (ask m) (mkClientEnv manager m.url))
      pure (m, replyOf answer)
    replyOf Nothing             = TooSlow
    replyOf (Just (Left err))   = Failed (whyFailed err)
    replyOf (Just (Right a))    = Arrived a

-- 💬 Why asking failed, in words for the club.
-- 聞けなかった理由を、読書会の言葉で
whyFailed :: ClientError -> Text
whyFailed err = case err of
  FailureResponse _ r
    | statusCode r.responseStatusCode == 404 -> "この作品を持っていません"
    | otherwise -> T.pack (show (statusCode r.responseStatusCode))
                     <> " と答えました"
  ConnectionError _         -> "つながりません"
  DecodeFailure _ _         -> "答えが読めません"
  UnsupportedContentType {} -> "答えが読めません"
  InvalidContentTypeHeader _ -> "答えが読めません"
-- ANCHOR_END: askAll

-- ANCHOR: sortReplies
-- ✅ Those who answered, with their answers.
-- 答えた人と、その答え
arrivedOnes :: [(Member, Reply a)] -> [(Text, a)]
arrivedOnes replies = [ (m.name, a) | (m, Arrived a) <- replies ]

-- 🙅 Those who did not, and why.
-- 答えなかった人と、その理由
missingOnes :: [(Member, Reply a)] -> [Missing]
missingOnes replies =
  [ Missing { member = m.name, why = w }
  | (m, r) <- replies, Just w <- [whyNot r] ]
  where
    whyNot (Arrived _) = Nothing
    whyNot TooSlow     = Just "時間内に答えませんでした"
    whyNot (Failed w)  = Just w
-- ANCHOR_END: sortReplies
-- ANCHOR_END: all
