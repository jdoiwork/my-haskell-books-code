module Main (main) where

-- ANCHOR: helpers
import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (forConcurrently)
import Data.Attoparsec.ByteString (IResult (..), feed, parse)
import qualified Data.ByteString as BS
import Data.ByteString.Builder (toLazyByteString)
import qualified Data.ByteString.Lazy as LBS
import Data.Coerce (Coercible, coerce)
import Data.List (sort)
import Network.Socket.ByteString (sendAll)
import qualified Data.Text as T
import System.Timeout (timeout)
import Test.Hspec
import Test.QuickCheck

import MiniMq.Net.Client
import MiniMq.Net.Protocol
import MiniMq.Net.Server
import MiniMq.Net.Wire
import MiniMq.Types
import MqAnswers

-- 🎲 Random requests and responses. Bodies may hold spaces, newlines
--    and Japanese: the length in front keeps them apart. Names keep the
--    rule of the wire: one word, no space, no newline.
-- でたらめな頼みごとと答え。本文には空白も改行も日本語も入る。
-- 先に書いた長さが、それを区切ってくれる。名前は手順書きの決まりを守る：
-- 1語で、空白も改行も入れない
instance Arbitrary Request where
  arbitrary = oneof
    [ DeclareQueue    <$> name
    , DeclareExchange <$> name <*> elements [minBound ..]
    , Bind            <$> name <*> name <*> name
    , Publish         <$> name <*> letter
    , Consume         <$> name
    ]

instance Arbitrary Response where
  arbitrary = oneof
    [ pure Ok, RoutedTo . getNonNegative <$> arbitrary, pure NoRoute
    , Refused . T.pack <$> listOf (elements "no such queue:")
    , Deliver <$> letter
    ]

-- 🏷️ A random name: one word, no space, no newline.
-- でたらめな名前：1語で、空白も改行もない
name :: Coercible T.Text n => Gen n
name = coerce . T.pack <$> listOf1 (elements "abcxyz.*#-")

-- ✉️ A random letter. The body may hold spaces, newlines and Japanese.
-- でたらめな手紙。本文には空白も改行も日本語も入る
letter :: Gen Message
letter = Message <$> name <*> (T.pack <$> listOf (elements "ab \n竜"))

-- 🧱 The bytes that a value is written as.
-- 値を書いたときのバイト列
bytesOf :: Wire a => a -> BS.ByteString
bytesOf = LBS.toStrict . toLazyByteString . render

-- 📖 Read from two chunks, as if the network cut the frame in two.
-- 2つのかたまりから読む（ネットワークが途中で切ったかのように）
readInTwo :: Wire a => Int -> BS.ByteString -> Maybe a
readInTwo at bytes =
  let (front, back) = BS.splitAt at bytes
  in  case feed (parse parser front) back of
        Done rest a | BS.null rest -> Just a
        _                          -> Nothing
-- ANCHOR_END: helpers

main :: IO ()
main = hspec $ do
  -- ANCHOR: spec-wire
  describe "the wire" $ do
    -- 書いたものを読むと、元に戻る
    it "reads back every request it writes" $
      property $ \r -> readInTwo 0 (bytesOf r) === Just (r :: Request)
    it "reads back every response it writes" $
      property $ \r -> readInTwo 0 (bytesOf r) === Just (r :: Response)
    -- どこで2つに切れても、同じように読める
    it "reads a request cut anywhere in two" $
      property $ \r -> forAll (choose (0, BS.length (bytesOf r))) $ \at ->
        readInTwo at (bytesOf r) === Just (r :: Request)
  -- ANCHOR_END: spec-wire

  -- ANCHOR: spec-server
  describe "the server" $ do
    -- 送った手紙が、受け手に届く
    it "delivers a published letter to a consumer" $ withServer $ \port -> do
      withClient port $ \c -> do
        _ <- request c (DeclareQueue "jobs")
        _ <- request c (DeclareExchange "quests" Topic)
        _ <- request c (Bind "quests" "quest.#" "jobs")
        request c (Publish "quests" (Message "quest.dragon" "Red dragon"))
          `shouldReturn` RoutedTo 1
      withClient port $ \c -> do
        request c (Consume "jobs") `shouldReturn` Ok
        nextLetter c `shouldReturn` Message "quest.dragon" "Red dragon"
    -- ないものを頼むと、理由つきで断られる
    it "refuses names it does not know" $ withServer $ \port ->
      withClient port $ \c -> do
        request c (Consume "nobody")
          `shouldReturn` Refused "no such queue: nobody"
        request c (Publish "kitchen" (Message "x" "y"))
          `shouldReturn` Refused "no such exchange: kitchen"
    -- 長い手紙のあとでも、最後の言葉（REFUSED）まで、全部届けてから切る
    it "says its last words in full before hanging up" $
      withServer $ \port -> do
        setUp port
        let long = Message "job" (T.replicate 4000000 "a")
        withClient port $ \c ->
          request c (Publish "post" long) `shouldReturn` RoutedTo 1
        withClient port $ \c -> do
          request c (Consume "jobs") `shouldReturn` Ok
          -- Wait a little: the writer is busy with the long letter now.
          -- 少し待つ。書き係は今、長い手紙を書いている最中
          threadDelay 100000
          sendAll (connSocket c) "HELLO\n"
          expect c `shouldReturn` Deliver long
          expect c `shouldReturn` Refused "cannot read: HELLO"
          receive c `shouldReturn` (Closed :: Received Response)
    -- 1語でない名前は、送る前に止める
    it "will not send a name that is not one word" $ withServer $ \port ->
      withClient port $ \c -> do
        request c (DeclareQueue "two words") `shouldThrow` anyIOException
        request c (DeclareQueue "jobs\nCONSUME jobs")
          `shouldThrow` anyIOException
        request c (DeclareQueue "jobs") `shouldReturn` Ok
    -- 3人の受け手が、1つのキューを分け合う。どの手紙も、ちょうど1回
    it "shares a queue among consumers, each letter exactly once" $
      withServer $ \port -> do
        setUp port
        withClient port $ \c ->
          mapM_ (request c . Publish "post" . letterNo) [1 .. 30]
        gathered <- forConcurrently [1 .. 3 :: Int] $ \_ ->
          withClient port $ \c -> request c (Consume "jobs") >> collect c
        sort (map body (concat gathered))
          `shouldBe` sort (map (body . letterNo) [1 .. 30])
    -- 受け取ってすぐ切った受け手の手紙は、もうどこにもない（この章の弱点）
    it "loses a letter whose consumer hangs up (the weak spot)" $
      withServer $ \port -> do
        setUp port
        withClient port $ \c -> request c (Publish "post" (letterNo 1))
        withClient port $ \c -> do
          _ <- request c (Consume "jobs")
          _ <- nextLetter c
          pure ()                        -- hang up without doing the job
        withClient port $ \c -> do
          _ <- request c (Consume "jobs")
          collect c `shouldReturn` []
  -- ANCHOR_END: spec-server

  -- 「トレーニング」
  describe "answers" $
    it "publishMany and takeLetters" $ withServer $ \port -> do
      setUp port
      withClient port $ \c ->
        publishMany c "post" (map letterNo [1, 2, 3])
          `shouldReturn` replicate 3 (RoutedTo 1)
      withClient port $ \c ->
        fmap (map body) (takeLetters c "jobs" 2) `shouldReturn` ["1", "2"]
      withClient port $ \c ->
        takeLetters c "nobody" 1 `shouldThrow` anyIOException
  -- ANCHOR: spec-where
  where
    -- 🏗️ A queue "jobs", bound to a Fanout desk "post".
    -- キュー jobs を作り、Fanout の仕分け台 post に結ぶ
    setUp port = withClient port $ \c -> do
      _ <- request c (DeclareQueue "jobs")
      _ <- request c (DeclareExchange "post" Fanout)
      _ <- request c (Bind "post" "" "jobs")
      pure ()
    -- 🔢 Letter number i.
    -- i 番の手紙
    letterNo i = Message "job" (T.pack (show (i :: Int)))
    -- 🧺 Every letter that comes within 0.3 seconds of the one before.
    -- 前の手紙から 0.3 秒以内に届く手紙を、全部集める
    collect c = do
      next <- timeout 300000 (nextLetter c)
      maybe (pure []) (\l -> (l :) <$> collect c) next
  -- ANCHOR_END: spec-where
