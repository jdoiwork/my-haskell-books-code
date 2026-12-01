-- ANCHOR: all
-- ANCHOR: imports
{-# LANGUAGE OverloadedRecordDot #-}
-- 🧪 The window opened to others: the keys, what goes out (and what
--    never does), and that every route only reads.
-- ほかの人に開く窓口のテスト：鍵、出ていくもの（と、決して出ないもの）、
-- どの道も読むだけであること
module ShareSpec
  ( shareSpec
  , sharedShelf
  , dragonFirst
  , dragonLater
  ) where

import Control.Monad (forM_, void)
import Data.Maybe (fromJust)
import Data.Aeson (encode)
import Data.ByteString (ByteString)
import Data.ByteString qualified as B
import Data.ByteString.Lazy qualified as LBS
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text.Encoding qualified as TE
import Data.Tree (flatten)
import Network.HTTP.Types (Method, methodDelete, methodGet, methodPatch,
                           methodPost, methodPut)
import Network.Wai (Application)
import Network.Wai.Handler.Warp (testWithApplication)

import Test.Hspec
import Test.Hspec.Wai hiding (pending)
import Test.Hspec.QuickCheck (prop)
import Test.QuickCheck

import Servant.Client (ClientError (..), ResponseF (..))
import Network.HTTP.Types (statusCode)

import Tsundoku.Api.Client (call, localApi)
import Tsundoku.Card (Card (..))
import Tsundoku.Examples
import Tsundoku.Search (Hit (..), trailTo)
import Tsundoku.Share
import Tsundoku.Share.Client
import Tsundoku.Share.Routes (ShareRoutes (..))
import Tsundoku.Share.Server
import Tsundoku.Shelf
import Tsundoku.Shelf.Memory (newMemoryShelf)
import Tsundoku.Types

import ShelfAnswers.Share.ETag (etagged)
import ShelfAnswers.Share.KeyLimit (keyLimit)
import ShelfAnswers.Share.Tagged (onlyTagged)
-- ANCHOR_END: imports

-- ANCHOR: helpers
-- 📚 A shelf in memory with the dragon book on it, read up to chapter 2,
--    with its two notes (one a spoiler on 1.2) and my own attributes.
--    first: works to put on the shelf before it, so that its numbers
--    are not the same as on another shelf.
-- メモリの本棚に、ドラゴン学を置く。第2章まで読み、感想2つ（1つは 1.2 への
-- ネタバレ）と、自分で決めた属性も。first は、先にしまう作品（番号が、
-- ほかの本棚とずれるように）
sharedShelf :: [Work] -> IO Shelf
sharedShelf first = do
  shelf <- newMemoryShelf
  mapM_ shelf.works.addWork first
  mapM_ shelf.custom.defineAttr libraryAttrs
  dragon <- shelf.works.addWork dragonBook
  void (shelf.reading.applyEvent dragon Start)
  forM_ dragonCard.notes (shelf.reading.addNote dragon)
  void (shelf.custom.editAttrs dragon dragonForm)
  card <- shelf.works.getCard dragon
  -- the log, moved onto this shelf's numbers (by the same headings)
  -- ログを、この本棚の番号に移す（同じ見出しで）
  let moved = [ LogLine l.readOn e | l <- dragonLog
              , Just c <- [card], e <- sameAs c l.readEntry ]
  mapM_ (shelf.reading.logReading dragon) moved
  pure shelf
  where
    sameAs c i =
      [ e | e <- entryIds c.work.contents
          , trailTo e c.work.contents == trailTo i dragonBook.contents ]

-- 📚 The dragon book first (numbered 1 to 8), or after two serials
--    (numbered from 45).
-- ドラゴン学が最初（番号 1〜8）か、連載2つのあと（番号は 45 から）
dragonFirst, dragonLater :: IO Shelf
dragonFirst = sharedShelf []
dragonLater = sharedShelf [copyistSerial, librarianSerial]

-- 🌐 The window for others on that shelf, showing two attributes.
-- その本棚に開く窓口。属性を2つ見せる
shareOn :: IO Shelf -> IO Application
shareOn made = shareApp (shownNames "推し度, 形") . glance <$> made

-- 🗝️ The dragon book's key, and the key of 1.2 (the spoiler's entry).
-- ドラゴン学の鍵と、1.2（ネタバレの項目）の鍵
dragonKey, spoilerEntry :: Text
dragonKey    = shareKey dragonBook
spoilerEntry = entryKey (trailTo (EntryId 4) dragonBook.contents)

-- 🙈 The body of the spoiler, as bytes to look for in an answer.
-- ネタバレの本文。答えの中から探すバイト列にして
spoilerBody :: ByteString
spoilerBody = TE.encodeUtf8 "火を吐かない種もいるとは！"
-- ANCHOR_END: helpers

-- ANCHOR: keySpec
shareSpec :: Spec
shareSpec = do
  describe "the keys" $ do
    -- 「空白と大文字・小文字は、鍵を変えない」
    it "does not change for spaces or case" $ do
      shareKey (named "はじめてのドラゴン学" "ギルド　図書室")
        `shouldBe` shareKey dragonBook
      shareKey (named "Dragon Book" "Guild Library")
        `shouldBe` shareKey (named "dragonbook" "guild  library")
    -- 「題か作者がちがえば、鍵もちがう」
    it "differs for another title or creator" $ do
      shareKey (named "はじめてのドラゴン学2" "ギルド図書室")
        `shouldNotBe` shareKey dragonBook
      shareKey (named "はじめてのドラゴン学" "王都図書館")
        `shouldNotBe` shareKey dragonBook
    -- 「番号がちがう本棚でも、作品と項目の鍵は同じ」
    it "is the same on shelves with other numbers" $ do
      first <- dragonFirst
      later <- dragonLater
      a <- first.works.listCards
      b <- later.works.listCards
      let dragonOn cards =
            [ w | (_, c) <- cards
                , let w = shareWork showNothing stranger c
                , w.summary.key == dragonKey ]
          keysOf w = concatMap flattenKeys w.toc
      map fst a `shouldBe` [WorkId 1]
      map fst b `shouldBe` [WorkId 1, WorkId 2, WorkId 3]
      map keysOf (dragonOn a) `shouldBe` map keysOf (dragonOn b)
      map (.toc) (dragonOn a) `shouldBe` map (.toc) (dragonOn b)
  -- ANCHOR_END: keySpec

  -- ANCHOR: exitSpec
  describe "what goes out" $ do
    -- 「何も言わない人には、ネタバレの本文を出さない」
    it "veils a spoiler for someone who says nothing" $
      (shareWork showNothing stranger dragonCard).notes `shouldBe`
        [ OpenNote [] "絵が多くて読みやすい" "2026-11-01T00:00:00Z" False
        , VeiledNote (trailTo (EntryId 4) dragonBook.contents) ]
    -- 「その項目を読んだと言う人には、見せる」
    it "opens it for a reader who says they read that entry" $ do
      let reader = stranger { readKeys = Set.singleton spoilerEntry }
      length [ () | OpenNote { spoiler = True } <-
                    (shareWork showNothing reader dragonCard).notes ]
        `shouldBe` 1
    -- 「属性は、名前を挙げたものだけ」
    it "shows only the attributes named" $ do
      let rules = shownNames "推し度, 形"
          card  = dragonFilled
      (shareWork rules stranger card).attrs
        `shouldBe` Map.fromList [("推し度", "4"), ("形", "紙")]
      (shareWork showNothing stranger card).attrs `shouldBe` Map.empty
    -- 「設定の名前は、カンマ（, と 、）で分け、前後の空白を落とす」
    it "reads the names in the setting" $
      shownNames " 推し度,形 、連載の状態 ,, " `shouldBe`
        ShareRules (Set.fromList ["推し度", "形", "連載の状態"])
    -- 「読んだと言わない限り、どの読む人にもネタバレの本文は出ない」
    prop "never lets out a spoiler not reached" $
      forAll readers $ \reader ->
        let shared = shareWork showNothing reader dragonCard
            out    = LBS.toStrict (encode shared)
        in  not (spoilerBody `contains` out)
  -- ANCHOR_END: exitSpec

  -- ANCHOR: routeSpec
  describe "the routes, only reading" $ with (shareOn dragonFirst) $ do
    -- 「一覧と作品1つ。番号はどこにもない」
    it "lists the works, and shows one by its key" $ do
      get "/works" `shouldRespondWith` 200
      get ("/works/" <> enc dragonKey) `shouldRespondWith` 200
        { matchBody = MatchBody $ \_ body ->
            if "\"id\"" `contains` LBS.toStrict body
              then Just "a number of the shelf went out"
              else Nothing
        }
    -- 「ない鍵は 404」
    it "says 404 for a key not on the shelf" $
      get "/works/0000000000000000" `shouldRespondWith` 404
    -- 「書くメソッドは、どの道でも 405」
    it "says 405 to every method that writes, on every route" $
      forM_ writes $ \method ->
        forM_ ["/works", "/works/" <> enc dragonKey] $ \path ->
          request method path [] "" `shouldRespondWith` 405
    -- 「何も言わずに聞けば、どの道の答えにもネタバレの本文はない」
    it "lets no spoiler out of any route, asked plainly" $
      forM_ ["/works", "/works/" <> enc dragonKey] $ \path ->
        get path `shouldRespondWith` 200
          { matchBody = MatchBody $ \_ body ->
              if spoilerBody `contains` LBS.toStrict body
                then Just ("a spoiler went out at " <> show path)
                else Nothing
          }
    -- 「?read= で 1.2 を読んだと言えば、見える」
    it "shows the spoiler to who says they read 1.2" $
      get ("/works/" <> enc dragonKey <> "?read=" <> enc spoilerEntry)
        `shouldRespondWith` 200
          { matchBody = MatchBody $ \_ body ->
              if spoilerBody `contains` LBS.toStrict body
                then Nothing
                else Just "the spoiler did not open"
          }
  -- ANCHOR_END: routeSpec

  -- ANCHOR: clientSpec
  describe "the client from the same type" $ do
    -- 「2つの本棚から、同じ鍵で同じ作品が届く」
    it "finds the same work by its key on two shelves" $ do
      appA <- shareOn dragonFirst
      appB <- shareOn dragonLater
      testWithApplication (pure appA) $ \portA ->
        testWithApplication (pure appB) $ \portB -> do
          envA <- localApi portA
          envB <- localApi portB
          a <- call envA (shareClient.work dragonKey [] False)
          b <- call envB (shareClient.work dragonKey [] False)
          fmap (.toc) a `shouldBe` fmap (.toc) b
          fmap (.summary.percent) a `shouldBe` Right (Just 62)
    -- 「ない鍵は、404 の失敗として返る」
    it "gets a 404 as a failure" $ do
      app <- shareOn dragonFirst
      testWithApplication (pure app) $ \port -> do
        env <- localApi port
        answer <- call env (shareClient.work "nope" [] False)
        case answer of
          Left (FailureResponse _ r) -> statusCode r.responseStatusCode
                                          `shouldBe` 404
          other -> expectationFailure (show other)
  -- ANCHOR_END: clientSpec

  -- ANCHOR: answersSpec
  describe "the answers" $ do
    -- 「ステップ1：「公開」のタグの作品だけが見える」
    it "sees only the works tagged 公開" $ do
      shelf <- dragonLater
      void (shelf.tagging.setTags (WorkId 3) (Set.singleton "公開"))
      let looking = onlyTagged "公開" (glance shelf)
      map fst <$> looking.listCards `shouldReturn` [WorkId 3]
      fmap (const ()) <$> looking.getCard (WorkId 1) `shouldReturn` Nothing
      fmap (map (.hitWork)) <$> looking.searchText "写本"
        `shouldReturn` Right []
      fmap (Set.fromList . map (.hitWork)) <$> looking.searchText "ドラゴン"
        `shouldReturn` Right (Set.singleton (WorkId 3))
    -- 「ステップ2：同じ ETag を送れば 304、ちがえば 200」
    describe "ETag" $ with (etagged <$> shareOn dragonFirst) $
      it "says 304 to a client with the same answer" $ do
        first <- get "/works"
        let tag = lookup "ETag" (simpleHeaders first)
        liftIO (tag `shouldSatisfy` (/= Nothing))
        request methodGet "/works" [("If-None-Match", fromJust tag)] ""
          `shouldRespondWith` 304
        request methodGet "/works" [("If-None-Match", "\"0\"")] ""
          `shouldRespondWith` 200
    -- 「ステップ3：読んだ鍵が 500 個までなら通り、501 個なら 400」
    describe "the limit of keys" $ with (keyLimit <$> shareOn dragonFirst) $
      it "takes 500 keys, and says no to 501" $ do
        let asking n = "/works/" <> enc dragonKey <> "?"
                       <> B.intercalate "&" (replicate n "read=x")
        get (asking 500) `shouldRespondWith` 200
        get (asking 501) `shouldRespondWith` 400
  -- ANCHOR_END: answersSpec
  where
    named t c =
      Work { title = t, creator = c, contents = dragonBook.contents }
    writes :: [Method]
    writes = [methodPost, methodPut, methodPatch, methodDelete]
    enc = TE.encodeUtf8
    contains needle hay = not (B.null (snd (B.breakSubstring needle hay)))
    flattenKeys e = e.key : concatMap flattenKeys e.children
    -- readers, not finished, who say they read any set of the dragon
    -- book's entries but 1.2
    -- 読み終えていない読む人。1.2 のほかなら、ドラゴン学の項目のどんな組を
    -- 読んだと言ってもよい
    readers = do
      ks <- sublistOf (filter (/= spoilerEntry)
                              (map keyOf (concatMap flatten dragonToc)))
      pure Reader { finished = False, readKeys = Set.fromList ks }
    keyOf e = entryKey (trailTo e.entryId dragonBook.contents)
-- ANCHOR_END: all
