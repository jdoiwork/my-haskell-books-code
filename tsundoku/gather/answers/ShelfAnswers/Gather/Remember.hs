-- ANCHOR: all
-- | Training: remember the club's answer for a while. Within that time,
--   the same answer comes back without asking the shelves again. Many
--   requests at once wait for one asking, not one each.
-- トレーニング：読書会の答えを、しばらく覚えておく。その間は、本棚に聞き
-- 直さずに、同じ答えを返す。同時にたくさん来ても、聞きに行くのは1回で、
-- ほかはそれを待つ
module ShelfAnswers.Gather.Remember (remember) where

import Control.Concurrent.MVar (modifyMVar, newMVar)
import Data.Time (NominalDiffTime, UTCTime, diffUTCTime)

-- 🧠 An action that runs `ask` at most once in every `keep` seconds, by
--    the clock given. The MVar holds the last answer and its time;
--    modifyMVar lets one caller in at a time, and puts the old value
--    back if asking throws (so a failure is not remembered).
-- ask を、keep 秒に多くて1回だけ動かす動き（時計は渡されたもの）。MVar は
-- 最後の答えとその時刻を持つ。modifyMVar は1人ずつ通し、聞くのに失敗して
-- 例外が出たら、前の値を戻す（失敗は覚えない）
remember :: NominalDiffTime -> IO UTCTime -> IO a -> IO (IO a)
remember keep clock ask = do
  box <- newMVar Nothing
  pure $ modifyMVar box $ \kept -> do
    now <- clock
    case kept of
      Just (at, answer) | diffUTCTime now at < keep -> pure (kept, answer)
      _ -> do
        answer <- ask
        pure (Just (now, answer), answer)
-- ANCHOR_END: all
