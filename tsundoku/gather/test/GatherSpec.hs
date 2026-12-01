-- ANCHOR: all
-- ANCHOR: imports
{-# LANGUAGE OverloadedRecordDot #-}
-- 🧪 Gathering the shelves: the members file, matching by keys and
--    trails (however the shelves numbered things), the meeting, works
--    alike, and asking real servers, some slow, one down.
-- 本棚を集めるテスト：メンバーのファイル、鍵と道順でそろえる（本棚が
-- どう番号を振っていても）、読書会、似ている作品、本物のサーバーに聞く
-- （遅い人も、止まっている人もいる）
module GatherSpec (gatherSpec) where

import Control.Concurrent (threadDelay)
import Control.Monad (replicateM_)
import Data.Text (Text)
import Data.Text qualified as T
import Control.Concurrent.Async (mapConcurrently)
import Data.IORef (atomicModifyIORef', modifyIORef', newIORef, readIORef)
import Data.Time (UTCTime, addUTCTime, diffUTCTime, getCurrentTime)
import Network.HTTP.Client (defaultManagerSettings, newManager)
import Network.HTTP.Types (methodPost, status200)
import Network.Wai (Application, responseLBS)
import Network.Wai.Handler.Warp (testWithApplication)
import Servant.Client (BaseUrl (..), Scheme (..))

import Test.Hspec
import Test.Hspec.QuickCheck (prop)
import Test.Hspec.Wai (request, shouldRespondWith, with)
import Test.QuickCheck

import Tsundoku.Card (Card, newCard)
import Tsundoku.Examples (dragonBook, dungeonGame, librarianSerial)
import Tsundoku.Gather
import Tsundoku.Gather.Ask
import Tsundoku.Gather.Examples
import Tsundoku.Gather.Server
import Tsundoku.Share
import Tsundoku.Share.Client (shareClient)
import Tsundoku.Share.Routes (ShareRoutes (..))
import Tsundoku.Share.Server (shareApp)
import Tsundoku.Shelf
import Tsundoku.Shelf.Memory (newMemoryShelf)

import ShelfAnswers.Gather.Most (alignByMost)
import ShelfAnswers.Gather.PileMates (pileMates)
import ShelfAnswers.Gather.Remember (remember)
-- ANCHOR_END: imports

-- ANCHOR: helpers
-- 📚 A member's shelf in memory: some other works first (so that the
--    numbers move), then their cards.
-- メンバーの、メモリの本棚：先にほかの作品をいくつか（番号がずれるように）、
-- それからその人のカード
shelfOf :: Int -> [Card] -> IO Shelf
shelfOf others cards = do
  shelf <- newMemoryShelf
  replicateM_ others (shelf.works.addWork librarianSerial)
  mapM_ (putCard shelf) cards
  pure shelf

-- 🗂️ What a member's window answers for the dragon book, asked plainly.
-- メンバーの窓口が、何も言わずに聞かれたときの、ドラゴン学の答え
dragonOf :: Shelf -> IO SharedWork
dragonOf shelf = do
  cards <- shelf.works.listCards
  case findShared (shareKey dragonBook) cards of
    Just card -> pure (shareWork showNothing stranger card)
    Nothing   -> fail "no dragon book"

-- 📇 The list a member's window answers.
-- メンバーの窓口が答える一覧
summariesOf :: Shelf -> IO [SharedSummary]
summariesOf shelf = map (shareSummary . snd) <$> shelf.works.listCards

-- 🌐 Run every member's window on a port of its own, then the test.
-- メンバーごとの窓口を、それぞれのポートで動かしてから、テストする
withWindows :: [Application] -> ([Int] -> IO a) -> IO a
withWindows []         go = go []
withWindows (a : rest) go =
  testWithApplication (pure a) $ \p -> withWindows rest (go . (p :))

-- 👀 A member's read-only window, showing no attributes.
-- メンバーの読むだけの窓口。属性は見せない
windowOf :: Shelf -> Application
windowOf shelf = shareApp showNothing (glance shelf)

-- 🐢 A window that takes this long (microseconds) to answer anything.
-- 何を聞かれても、これだけかかって答える窓口
slowWindow :: Int -> Application
slowWindow wait _ respond = do
  threadDelay wait
  respond (responseLBS status200 [] "[]")

-- 👥 A member at a port of this machine.
-- このマシンのポートにいるメンバー
at :: Text -> Int -> Member
at who p = Member { name = who, url = BaseUrl Http "127.0.0.1" p "" }

-- 🧺 The gatherer, waiting this long for each shelf.
-- 本棚ごとに、これだけ待つ集め役
gathererOf :: Int -> [Member] -> IO Gatherer
gathererOf wait ms = do
  manager <- newManager defaultManagerSettings
  pure Gatherer { members = ms, manager = manager, limit = wait }

dragonKey :: Text
dragonKey = shareKey dragonBook
-- ANCHOR_END: helpers

-- ANCHOR: membersSpec
gatherSpec :: Spec
gatherSpec = do
  describe "the members file" $ do
    -- 「名前に空白があってよい。空の行と # の行は飛ばす」
    it "reads names with spaces, and skips comments" $
      fmap (map (.name)) (readMembers
        (T.unlines [ "# 読書会", ""
                   , "ラムダくん http://127.0.0.1:8090"
                   , "TS くん  http://192.168.1.12:8090" ]))
        `shouldBe` Right ["ラムダくん", "TS くん"]
    -- 「読めない行は、行の番号と一緒に、全部言う」
    it "says every line it cannot read, with its number" $
      readMembers "ラムダくん\nTS くん ftp://x\nPython くん http://a:1\n"
        `shouldBe` Left [ "1 行目：名前と URL が要ります"
                        , "2 行目：URL が読めません：ftp://x" ]
    -- 「同じ名前が2回あれば言う」
    it "says a name written twice" $
      readMembers "A http://a:1\nA http://b:2\n"
        `shouldBe` Left ["同じ名前が2回あります：A"]
  -- ANCHOR_END: membersSpec

  -- ANCHOR: matchSpec
  describe "matching by keys and trails" $ do
    -- 「同じ作品は、鍵でまとまる。多くの人が持つ作品から」
    it "puts the same work together by its key" $ do
      lambda <- shelfOf 0 lambdaCards >>= summariesOf
      ts     <- shelfOf 0 tsCards >>= summariesOf
      let works = together [("ラムダくん", lambda), ("TS くん", ts)]
      map (\w -> (w.title, length w.readers)) works `shouldBe`
        [ ("はじめてのドラゴン学", 2), ("図書室の司書に転生した件", 2)
        , ("迷宮図書館の写本係", 2), ("最後のドラゴン", 1) ]
    -- 「目次の食いちがいは、そろわなかった項目として残す」
    it "keeps the entries not on every table, with who has them" $ do
      lambda <- shelfOf 0 lambdaCards >>= dragonOf
      python <- shelfOf 0 pythonCards >>= dragonOf
      let (common, others) =
            align [("ラムダくん", lambda), ("Python くん", python)]
      length common `shouldBe` 7
      others `shouldBe`
        [ Unmatched ["第1部 ドラゴンを知る", "第2章 すみかと季節"]
                    ["ラムダくん"]
        , Unmatched ["第1部 ドラゴンを知る", "第2章 住みかと季節"]
                    ["Python くん"] ]
    -- 「本棚がどう番号を振っていても、読書会は同じ」
    prop "gives the same meeting however the shelves numbered things" $
      forAll (vectorOf 3 (chooseInt (0, 4))) $ \befores -> ioProperty $ do
        let meet bs = do
              ws <- sequence [ shelfOf b cs >>= dragonOf
                             | (b, (_, cs)) <- zip bs clubCards ]
              pure (meeting dragonKey 3 [] (zip (map fst clubCards) ws))
        shifted <- meet befores
        plain   <- meet [0, 0, 0]
        pure (shifted === plain)
  -- ANCHOR_END: matchSpec

  -- ANCHOR: meetingSpec
  describe "the meeting" $ do
    -- 「だれがどこまで。今日は、みんなが読んだ第1章まで話せる」
    it "says who is where, and up to where all may talk" $ do
      ws <- sequence [ shelfOf 0 cs >>= dragonOf | (_, cs) <- clubCards ]
      let m = meeting dragonKey 3 [] (zip (map fst clubCards) ws)
      map (\s -> (s.member, s.percent, fmap last s.through)) m.standings
        `shouldBe` [ ("ラムダくん",  Just 100, Just "第4章 怒らせたときは")
                   , ("TS くん",     Just 62,  Just "1.2 火を吐くもの")
                   , ("Python くん", Just 8,   Just "第1章 見分け方") ]
      fmap last m.meetingPoint `shouldBe` Just "第1章 見分け方"
    -- 「聞き直すのは、届いた覆いがあるときだけ」
    it "asks again only for veiled notes the reader has reached" $ do
      lambda <- shelfOf 0 lambdaCards >>= dragonOf
      ts     <- shelfOf 3 tsCards >>= dragonOf
      python <- shelfOf 0 pythonCards >>= dragonOf
      toAsk ts lambda `shouldBe`
        Just ([entryKey ["第1部 ドラゴンを知る", "第1章 見分け方",
                         "1.2 火を吐くもの"]], False)
      toAsk python lambda `shouldBe` Nothing
      toAsk lambda ts `shouldBe` Nothing
  -- ANCHOR_END: meetingSpec

  -- ANCHOR: alikeSpec
  describe "works alike" $ do
    -- 「ドラゴン学がすきな2人は、写本係も司書もすき」
    it "finds what the same people liked" $ do
      lists <- sequence [ (,) who <$> (shelfOf 0 cs >>= summariesOf)
                        | (who, cs) <- clubCards ]
      map (\a -> (a.title, a.both, a.oneOf, a.percent))
          (alsoLiked 2 dragonKey lists)
        `shouldBe` [ ("迷宮図書館の写本係", 2, 2, 100)
                   , ("図書室の司書に転生した件", 2, 3, 67) ]
    -- 「1人しか重ならない組は、外す」
    it "leaves out a pair only one person shares" $ do
      lists <- sequence [ (,) who <$> (shelfOf 0 cs >>= summariesOf)
                        | (who, cs) <- clubCards ]
      let librarian = shareKey librarianSerial
      map (.title) (alsoLiked 1 librarian lists)
        `shouldContain` ["王都の路地裏探偵"]
      map (.title) (alsoLiked 2 librarian lists)
        `shouldNotContain` ["王都の路地裏探偵"]
  -- ANCHOR_END: alikeSpec

  -- ANCHOR: askSpec
  describe "asking real windows" $ do
    -- 「遅い人と止まっている人がいても、ほかの人の答えで読書会を開く」
    it "opens the club with those who answered, and says who did not" $ do
      apps <- mapM (\(_, cs) -> windowOf <$> shelfOf 0 cs) clubCards
      withWindows (apps ++ [slowWindow 3000000]) $ \ports -> do
        let live = zipWith at (map fst clubCards) ports
            slow = at "Go くん" (last ports)
            down = at "Rust くん" 1
        g <- gathererOf 500000 (take 3 live ++ [slow, down])
        replies <- askAll g.manager g.limit g.members (const shareClientWorks)
        map fst (arrivedOnes replies)
          `shouldBe` ["ラムダくん", "TS くん", "Python くん"]
        missingOnes replies `shouldBe`
          [ Missing "Go くん"   "時間内に答えませんでした"
          , Missing "Rust くん" "つながりません" ]
    -- 「並行に聞くので、遅い4人に聞いても、1人ぶんの時間で終わる」
    it "asks at once: four slow windows take the time of one" $
      withWindows (replicate 4 (slowWindow 3000000)) $ \ports -> do
        g <- gathererOf 400000 [ at (tshow p) p | p <- ports ]
        start   <- getCurrentTime
        replies <- askAll g.manager g.limit g.members (const shareClientWorks)
        end     <- getCurrentTime
        length (missingOnes replies) `shouldBe` 4
        realToFrac (diffUTCTime end start) `shouldSatisfy` (< (1.2 :: Double))
    -- 「TS くんの目で見ると、1.2 へのネタバレだけが開く」
    it "opens only the spoilers the viewer has reached" $ do
      apps <- sequence [ windowOf <$> shelfOf b cs
                       | (b, (_, cs)) <- zip [0, 2, 1] clubCards ]
      withWindows apps $ \ports -> do
        g <- gathererOf 2000000 (zipWith at (map fst clubCards) ports)
        plain  <- meetOn g dragonKey Nothing
        asTs   <- meetOn g dragonKey (Just "TS くん")
        nobody <- meetOn g dragonKey (Just "Go くん")
        let bodies m = [ b | n <- m.notes, OpenNote { body = b } <- [n.note] ]
        bodies plain  `shouldBe` ["絵が多くて読みやすい"]
        bodies asTs   `shouldBe`
          ["絵が多くて読みやすい", "火を吐かない種もいるとは！"]
        bodies nobody `shouldBe` bodies plain
        fmap last asTs.meetingPoint `shouldBe` Just "第1章 見分け方"
  -- ANCHOR_END: askSpec

  -- ANCHOR: routeSpec
  describe "the gathering server" $
    with (gatherApp <$> gathererOf 100000 []) $
    -- 「集めるサーバーも、書くメソッドは 405」
    it "says 405 to a method that writes" $
      request methodPost "/club" [] "" `shouldRespondWith` 405
  -- ANCHOR_END: routeSpec

  -- ANCHOR: answersSpec
  describe "the answers" $ do
    -- 「ステップ1：覚えている間は聞き直さない。過ぎたら聞き直す」
    it "asks again only after the time to keep" $ do
      asks <- newIORef (0 :: Int)
      now  <- newIORef (read "2026-12-01 20:00:00 UTC" :: UTCTime)
      let ask = atomicModifyIORef' asks (\n -> (n + 1, n + 1))
      cached <- remember 60 (readIORef now) ask
      answers <- sequence [cached, cached]
      modifyIORef' now (addUTCTime 61)
      later <- cached
      (answers, later) `shouldBe` ([1, 1], 2)
    -- 「ステップ1：同時に10人来ても、聞きに行くのは1回」
    it "asks once for ten at the same moment" $ do
      asks   <- newIORef (0 :: Int)
      let ask = do
            threadDelay 50000
            atomicModifyIORef' asks (\n -> (n + 1, n + 1))
      cached <- remember 60 getCurrentTime ask
      answers <- mapConcurrently id (replicate 10 cached)
      answers `shouldBe` replicate 10 1
    -- 「ステップ2：多数決なら、2人の「すみか」が数に入る」
    it "keeps the entries most members have" $ do
      ws <- sequence [ shelfOf 0 cs >>= dragonOf | (_, cs) <- clubCards ]
      let most = alignByMost (zip (map fst clubCards) ws)
      map (last . snd) most `shouldContain` ["第2章 すみかと季節"]
      map (last . snd) most `shouldNotContain` ["第2章 住みかと季節"]
      length most `shouldBe` 8
    -- 「ステップ3：2人以上が積んだ作品」
    it "finds the works two or more members piled" $ do
      piled <- sequence
        [ (,) who <$> (shelfOf 0 [newCard dragonBook, newCard dungeonGame]
                         >>= summariesOf)
        | who <- ["A", "B"] ]
      one <- (,) "C" <$> (shelfOf 0 [newCard dungeonGame] >>= summariesOf)
      pileMates (one : piled) `shouldBe`
        [ ("ダンジョン司書", ["C", "A", "B"])
        , ("はじめてのドラゴン学", ["A", "B"]) ]
  -- ANCHOR_END: answersSpec
  where
    tshow = T.pack . show
    shareClientWorks = shareClient.works
-- ANCHOR_END: all
