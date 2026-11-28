-- ANCHOR: head
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}
module Main (main) where

import Data.Aeson (decode, encode)
import qualified Data.ByteString as BS
import qualified Data.Text as T
import Options.Applicative
import Test.Hspec
import Test.Hspec.Wai
import Test.Hspec.Wai.JSON (json)
import Test.Hspec.Wai.Matcher (bodyEquals)
import Test.QuickCheck
import Control.Concurrent.STM
import Data.IORef
import Data.List (isPrefixOf, sort)
import qualified Data.Map as Map
import qualified Data.Text.IO as TIO
import System.Directory (listDirectory)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)

import MiniSearch.Answers
import MiniSearch.Command.Cli
import MiniSearch.Command.Report
import MiniSearch.Engine.Index
import MiniSearch.Engine.Search
import MiniSearch.Files.Load
import MiniSearch.Files.Store
import MiniSearch.Measure.Naive
import MiniSearch.Samples
import MiniSearch.Server.Api
import MiniSearch.Server.Config
import MiniSearch.Server.Live
import MiniSearch.Server.Query
import MiniSearch.Text.Bigram
import MiniSearch.Text.Snippet
import MiniSearch.Text.Tokenize
import MiniSearch.Text.Tokenizer
import MiniSearch.Types

vocabulary :: [T.Text]
vocabulary = ["dragon", "fire", "ice", "gold", "slime", "cave"]

genQuery :: Gen T.Text
genQuery = T.unwords <$> listOf1 (elements vocabulary)

-- 🎯 Two scores are the same, up to rounding.
-- 2つの点数が、丸めの誤差を除いて同じ
close :: Double -> Double -> Bool
close a b = abs (a - b) < 1e-9

genDocs :: Gen [Document]
genDocs = do
  n <- chooseInt (0, 8)
  mapM genDoc [1 .. n]
  where
    genDoc i = do
      ws <- listOf (elements vocabulary)
      pure (Document (DocId (fromIntegral i)) (T.pack (show i))
                     (T.unwords ws))
-- ANCHOR_END: head

-- ANCHOR: parse
-- 🧪 Read the arguments the same way as the real command.
-- 本物のコマンドと同じように、引数を読む
parseArgs :: [String] -> Maybe Command
parseArgs args =
  getParseResult (execParserPure defaultPrefs commandInfo args)
-- ANCHOR_END: parse

-- ANCHOR: archhelpers
-- 🏛️ The pure core: these modules must not touch the outside world.
-- 純粋な核：このモジュールたちは、外の世界に触れてはいけない
coreNames :: [String]
coreNames =
  map ("MiniSearch." <>)
    [ "Types", "Text.Tokenize", "Text.Bigram", "Text.Tokenizer"
    , "Engine.Index", "Engine.Search", "Text.Snippet", "Server.Query"
    , "Command.Report", "Server.Config", "Command.Number" ]

-- 📂 Their files: each dot of the name becomes a slash
--    (MiniSearch.Text.Tokenize is src/MiniSearch/Text/Tokenize.hs).
-- それぞれのファイル（名前の . を / にする）
coreModules :: [FilePath]
coreModules = [ "src/" <> map slash m <> ".hs" | m <- coreNames ]
  where
    slash '.' = '/'
    slash c   = c

-- 🚫 Modules that touch files, threads, or the network.
-- ファイル、スレッド、ネットワークに触れるモジュール
outsideModules :: [String]
outsideModules =
  [ "System.", "Control.Concurrent", "Network.", "Data.IORef"
  , "Data.Text.IO", "Data.ByteString", "Data.Time.Clock", "GHC.IO"
  , "Control.Monad.STM" ]

-- 🔎 The import lines of a file that bring in an outside module.
-- ファイルの import の行のうち、外の世界のモジュールを持ちこむもの
importsOutside :: FilePath -> IO [String]
importsOutside = importsAnyOf outsideModules

-- 🧭 Our own modules (MiniSearch.*) that the core may import: only
--    the core itself. Any other (Cli, Live, Store, and those still to
--    come) is a door from the core to the shell.
-- 核が import してよい自分たちのモジュール（MiniSearch.*）は、核だけ。
-- それ以外（Cli・Live・Store、これから足すものも）は、核から殻への扉
importsShell :: FilePath -> IO [String]
importsShell path = do
  ours <- importsAnyOf ["MiniSearch."] path
  let name l = drop 2 (dropWhile (/= ':') l)
  pure [ l | l <- ours, name l `notElem` coreNames ]

importsAnyOf :: [String] -> FilePath -> IO [String]
importsAnyOf forbidden path = do
  source <- TIO.readFile path
  let imported l = case words (T.unpack l) of
        ("import" : "qualified" : m : _) -> Just m
        ("import" : m : _)               -> Just m
        _                                -> Nothing
      bad = [ path <> ": " <> m
            | Just m <- map imported (T.lines source)
            , any (`isPrefixOf` m) forbidden ]
  pure bad
-- ANCHOR_END: archhelpers

-- ANCHOR: answer3
-- 🐛 The answer of step 3: Debug.Trace is not allowed in the core either.
-- ステップ3の解答：Debug.Trace も、核では使わない
outsideModulesWithTrace :: [String]
outsideModulesWithTrace =
  [ "System.", "Control.Concurrent", "Network.", "Data.IORef"
  , "Data.Text.IO", "Data.ByteString", "Data.Time.Clock", "GHC.IO"
  , "Control.Monad.STM"
  , "Debug.Trace" ]
-- ANCHOR_END: answer3

-- ANCHOR: name
-- 🏷️ The name of the tokenizer in a config.
-- 設定の中のトークナイザーの名前
name :: Config -> T.Text
name = tokenizerName . configTokenizer
-- ANCHOR_END: name

-- 📝 Tests with examples, kept from the design chapter.
-- 例のテスト（設計の章から、そのまま残す）
exampleTests :: Spec
exampleTests = do
  -- 「トークンに切る」
  describe "tokenize" $
    -- 「小文字にして、記号とよくある単語を捨てる」
    it "lowers, and drops punctuation and stop words" $
      tokenize "The red Dragon, of fire!"
        `shouldBe` [Token "red", Token "dragon", Token "fire"]

  -- 「検索する」
  describe "search" $ do
    -- 「すべての単語を含む文書だけを返す」
    it "returns only documents with all the words" $
      map hitTitle (search sampleIndex "dragon fire")
        `shouldBe` ["Dragon Tamer", "Ice Dragon", "Red Dragon"]

    -- 「知らない単語なら、何も返さない」
    it "returns nothing for an unknown word" $
      search sampleIndex "unicorn" `shouldBe` []

    -- 「同じ単語を2回書いても、1回と同じ」
    it "a word twice counts as once" $
      search sampleIndex "dragon dragon"
        `shouldBe` search sampleIndex "dragon"

    -- 「同じ点数なら、番号の小さい順」
    it "ties go to the smaller number first" $
      let twins = [ Document (DocId 2) "Twin" "dragon"
                  , Document (DocId 1) "Twin" "dragon" ]
      in map hitDoc (search (buildIndex twins) "dragon")
           `shouldBe` [DocId 1, DocId 2]

  -- 「珍しい単語ほど、IDF が大きい」
  describe "inverseDocFrequency" $
    -- 「1つにしか出ない lava は、3つに出る dragon より大きい」
    it "is larger for a rarer word" $
      inverseDocFrequency (Token "lava") sampleIndex
        `shouldSatisfy` (> inverseDocFrequency (Token "dragon") sampleIndex)

-- ⚖️ Properties, kept from the design chapter.
-- 性質（設計の章から、そのまま残す）
propertyTests :: Spec
propertyTests =
  -- 「性質」
  describe "properties" $ do
    -- 「当たるのは、問い合わせの単語を全部含む文書で、そのすべて」
    it "hits are exactly the documents with all the query tokens" $
      property $ forAll genDocs $ \docs -> forAll genQuery $ \q ->
        let tokens   = tokenize q
            -- Read each document itself, not the index.
            -- インデックスではなく、文書そのものを読む
            wordsOf d = tokenize (docTitle d <> " " <> docBody d)
            expected = [ docId d | d <- docs
                                 , all (`elem` wordsOf d) tokens ]
            actual   = map hitDoc (search (buildIndex docs) q)
        in sort actual === sort expected

    -- 「結果は、点の高い順に並ぶ」
    it "hits are sorted by score, high first" $
      property $ forAll genDocs $ \docs -> forAll genQuery $ \q ->
        let scores = map hitScore (search (buildIndex docs) q)
        in and (zipWith (>=) scores (drop 1 scores))

    -- 「文書を入れる順番を変えても、同じインデックスになる」
    it "the order of documents does not matter" $
      property $ forAll genDocs $ \docs ->
        forAll (shuffle docs) $ \shuffled ->
          buildIndex docs === buildIndex shuffled


main :: IO ()
main = hspec $ do
  exampleTests
  propertyTests

  -- 「文書を読む」
  describe "toDocument" $
    -- 「1行目が題、残りが本文」
    it "takes the first line as the title" $
      toDocument (DocId 3) "Slime\nSoft and blue.\n"
        `shouldBe` Document (DocId 3) "Slime" "Soft and blue.\n"

  -- 「抜粋」
  describe "snippet" $ do
    -- 「当たった単語を [ ] で囲む」
    it "marks the hit words" $
      snippet 2 (tokenize "fire") "Lava flows in the fire cave today"
        `shouldBe` "... in the [fire] cave today"

    -- 「長い本文は、両端を ... にする」
    it "cuts a long body with ..." $
      snippet 1 (tokenize "c") "a b c d e"
        `shouldBe` "... b [c] d ..."

  -- 「検索結果の表示」
  describe "formatResults" $ do
    let index = buildIndex sampleDocs
    -- 「順位、題、点数、抜粋を並べる」
    it "shows rank, title, score and snippet" $
      formatResults english index "slime" (search index "slime")
        `shouldBe` T.unlines
          [ "1. Slime (0.32)"
          , "   A [slime] is soft and blue. It eats moss in the ..."
          ]

    -- 「何も当たらなければ、そう言う」
    it "says so when nothing matches" $
      formatResults english index "unicorn" []
        `shouldBe` "No documents match \"unicorn\".\n"

  -- 「コマンドライン」
  describe "commandInfo" $ do
    -- 「検索の単語を1つにつなぐ」
    it "joins the search words" $
      parseArgs ["search", "-n", "3", "red", "dragon"]
        `shouldBe` Just
          (SearchCmd (SearchOptions "index.json" 3 "red dragon"))

    -- 「0 件の表示は断る」
    it "rejects a limit of 0" $
      parseArgs ["search", "-n", "0", "dragon"] `shouldBe` Nothing

    -- 「数字だけを数として読む（0x5 や、Int に入らない数は断る）」
    it "reads digits only, and refuses 0x5 and numbers too big for Int" $ do
      parseArgs ["search", "-n", "0x5", "dragon"] `shouldBe` Nothing
      parseArgs ["search", "-n", "18446744073709551617", "dragon"]
        `shouldBe` Nothing
      parseArgs ["search", "-n", " 7", "dragon"] `shouldBe` Nothing

    -- 「単語がなければ断る」
    it "needs at least one word" $
      parseArgs ["search"] `shouldBe` Nothing

  -- 「門番」
  describe "parseSearchQuery" $ do
    -- 「前後の空白を取り、トークンに切る」
    it "strips the text and cuts it into tokens" $
      fmap queryTokens (parseSearchQuery english "  Red Dragon ")
        `shouldBe` Right [Token "red", Token "dragon"]

    -- 「ストップワードだけなら断る」
    it "rejects only stop words" $
      fmap queryText (parseSearchQuery english "the of")
        `shouldBe` Left NoSearchableWords

    -- 「境目の両側：200 字と 201 字、10 語と 11 語、空白だけ」
    it "takes 200 characters and 10 words, not 201 or 11" $ do
      let manyWords k =
            T.unwords [T.pack ('w' : show i) | i <- [1 .. k :: Int]]
      fmap queryText (parseSearchQuery english (T.replicate 200 "a"))
        `shouldBe` Right (T.replicate 200 "a")
      fmap queryText (parseSearchQuery english (T.replicate 201 "a"))
        `shouldBe` Left (QueryTooLong 201)
      fmap (length . queryTokens) (parseSearchQuery english (manyWords 10))
        `shouldBe` Right 10
      fmap queryText (parseSearchQuery english (manyWords 11))
        `shouldBe` Left (TooManyWords 11)
      fmap queryText (parseSearchQuery english "   ")
        `shouldBe` Left EmptyQuery

    -- 「記号でつないでも、語の数は同じ」
    it "counts words joined by commas too" $
      fmap queryText (parseSearchQuery english (T.intercalate ","
          [T.pack ('w' : show i) | i <- [1 .. 11 :: Int]]))
        `shouldBe` Left (TooManyWords 11)

  -- 「件数の門番」
  describe "parseLimit" $
    -- 「指定なしは 10。1 と 50 は通し、0 と 51 は断る」
    it "is 10 by default, takes 1 and 50, not 0 or 51" $
      map (fmap limitValue . parseLimit)
        [Nothing, Just 1, Just 50, Just 0, Just 51]
        `shouldBe` [ Right 10, Right 1, Right 50
                   , Left (LimitOutOfRange 0), Left (LimitOutOfRange 51) ]

  -- ANCHOR: wai
  -- 「Web API」
  with (app <$> newLive english (pure sampleDocs)) $
    describe "GET /search" $ do
      -- 「当たった数と、件数までのヒットを返す」
      it "returns the total and up to limit hits" $
        get "/search?q=dragon%20fire&limit=1"
          `shouldRespondWith` 200
            { matchBody = bodyEquals (encode (SearchResponse
                "dragon fire" 3
                [HitView "0000000000000006" "Dragon Tamer"
                   0.49302709040113113
                   ( "A [dragon] tamer speaks to a [dragon]"
                       <> " with a flute. A ..." )]))
            }

      -- 「q がなければ、JSON のメッセージで 400」
      it "answers 400 with a JSON message without q" $
        get "/search"
          `shouldRespondWith` [json|{"message": "the query q is empty"}|]
            { matchStatus = 400 }

      -- 「件数が多すぎれば 400」
      it "answers 400 for a too large limit" $
        get "/search?q=dragon&limit=51" `shouldRespondWith` 400

      -- 「長すぎる問い合わせは 400」
      it "answers 400 for a too long query" $
        get ("/search?q=" <> BS.replicate 201 97) `shouldRespondWith` 400
  -- ANCHOR_END: wai

  with (app <$> newLive english (pure sampleDocs)) $
    describe "GET /docs/{id}" $ do
      -- 「ある番号なら、その文書」
      it "answers the document for a known id" $
        get "/docs/0000000000000005"
          `shouldRespondWith` 200
            { matchBody = bodyEquals (encode (DocumentView
                "0000000000000005" "Goblin Camp"
                ( "Goblins steal gold from travelers"
                    <> " and hide it in the forest." )))
            }

      -- 「ない番号なら 404」
      it "answers 404 for an unknown id" $
        get "/docs/0000000000000099" `shouldRespondWith` 404

  -- ANCHOR: naive
  -- 「お手本（素朴な版）と比べる」
  describe "the fast version" $ do
    -- 「インデックスは、お手本と同じ」
    it "builds the same index as the naive one" $
      property $ forAll genDocs $ \docs ->
        buildIndex docs === buildIndexNaive docs

    -- 「1つずつ入れても（addDocument）、一度に作っても、同じ」
    it "adding one by one builds the same index" $
      property $ forAll genDocs $ \docs ->
        foldl' (flip addDocument) emptyIndex docs === buildIndex docs

    -- 「検索の結果も、お手本と同じ（点数は誤差まで）」
    it "finds the same hits as the naive one" $
      property $ forAll genDocs $ \docs -> forAll genQuery $ \q ->
        let index = buildIndex docs
            fast  = search index q
            slow  = searchNaive index q
        in map hitDoc fast === map hitDoc slow
             .&&. and (zipWith close (map hitScore fast)
                                     (map hitScore slow))
  -- ANCHOR_END: naive

  -- ANCHOR: store
  -- 「保存する」
  describe "saveIndex" $
    -- 「書いている途中で失敗しても、前のインデックスが残る」
    it "keeps the old index if writing fails midway" $
      withSystemTempDirectory "minisearch" $ \dir -> do
        let path  = dir </> "index.json"
            index = buildIndex sampleDocs
        saveIndex path english index
        -- An index that blows up while it is being written.
        -- 書いている途中で、爆発するインデックス
        saveIndex path english (error "boom") `shouldThrow` errorCall "boom"
        fmap snd <$> loadIndex path `shouldReturn` Right index
        -- No half-written file is left behind.
        -- 書きかけのファイルも残らない
        listDirectory dir `shouldReturn` ["index.json"]
  -- ANCHOR_END: store

  -- 「バイナリーで保存して読み戻す」
  describe "saveIndex and loadIndex" $
    it "keeps the index the same in binary" $
      withSystemTempDirectory "minisearch" $ \tmp -> do
        let index = buildIndex sampleDocs
            path  = tmp </> "index.bin"
        saveIndex path english index
        loaded <- loadIndex path
        fmap snd loaded `shouldBe` Right index

  -- ANCHOR: monoid
  -- 「インデックスを合わせる」
  describe "Index as a Monoid" $ do
    -- 「2つに分けて作って合わせても、同じインデックス」
    it "building two halves and merging is the same" $
      property $ forAll genDocs $ \docs -> forAll (chooseInt (0, 8)) $ \k ->
        let (xs, ys) = splitAt k docs
        in buildIndex xs <> buildIndex ys === buildIndex docs

    -- 「並列に作っても、同じインデックス」
    it "the parallel build is the same" $
      property $ forAll genDocs $ \docs -> forAll (chooseInt (1, 3)) $ \n ->
        buildIndexParallel n docs === buildIndex docs
  -- ANCHOR_END: monoid

  -- ANCHOR: ids
  -- 「文書の番号」
  describe "document ids" $ do
    -- 「名前と中身の SHA-256 の頭16文字（shasum -a 256 で求めた値）」
    it "is the first 16 hex digits of SHA-256 of the name and bytes" $
      docIdText (fileDocId "slime.txt" "Slime\nSoft and blue.\n")
        `shouldBe` "a0d3e1943e72073b"

    -- 「中身が同じでも、名前がちがえば別の番号」
    it "gives different ids to different names with the same bytes" $ do
      fileDocId "a.txt" "Slime" `shouldNotBe` fileDocId "b.txt" "Slime"
      -- The \0 keeps the name and the bytes apart.
      -- \0 が、名前と中身の境目を守る
      fileDocId "ab" "c" `shouldNotBe` fileDocId "a" "bc"

    -- 「ほかのファイルが増えても、同じファイルは同じ番号のまま」
    it "keeps the id of a file when another file is added" $
      withSystemTempDirectory "minisearch" $ \dir -> do
        writeFile (dir </> "slime.txt") "Slime\nSoft and blue.\n"
        older <- readDocuments dir
        -- A new file that comes first in name order.
        -- 名前の順で先頭に来る、新しいファイル
        writeFile (dir </> "elf-village.txt") "Elf Village\nTall trees.\n"
        newer <- readDocuments dir
        let idOf title docs = [ docId d | d <- docs, docTitle d == title ]
        length older `shouldBe` 1
        idOf "Slime" newer `shouldBe` idOf "Slime" older

    -- 「中身を変えて作り直すと、古い番号では見つからない」
    it "forgets the old id when the contents change" $
      withSystemTempDirectory "minisearch" $ \dir -> do
        let path = dir </> "slime.txt"
        writeFile path "Slime\nSoft and blue.\n"
        live  <- newLive english (readDocuments dir)
        [old] <- Map.keys . indexDocs <$> currentIndex live
        writeFile path "Slime\nSoft and red.\n"
        started <- startReindex live
        waitIdle live
        docs <- indexDocs <$> currentIndex live
        started `shouldBe` True
        -- The new contents are there, but not under the old id.
        -- 新しい中身はある。でも、古い番号では引けない
        map docBody (Map.elems docs) `shouldBe` ["Soft and red.\n"]
        Map.lookup old docs `shouldBe` Nothing
  -- ANCHOR_END: ids

  -- ANCHOR: live
  -- 「生きているインデックス」
  describe "Live" $
    -- 「作り直しのあいだも古いインデックスで検索でき、2つ目は断る」
    it "keeps the old index while rebuilding, and refuses a second" $ do
      docsRef <- newIORef (take 2 sampleDocs)
      -- A gate that holds the rebuild until we open it.
      -- 開けるまで、作り直しを止めておく門
      gate <- newTVarIO True
      let source = do
            atomically (readTVar gate >>= check)
            readIORef docsRef
      live <- newLive english source
      writeIORef docsRef sampleDocs
      atomically (writeTVar gate False)
      first  <- startReindex live
      second <- startReindex live
      during <- documentCount <$> currentIndex live
      atomically (writeTVar gate True)
      waitIdle live
      done   <- documentCount <$> currentIndex live
      (first, second, during, done) `shouldBe` (True, False, 2, 6)
  -- ANCHOR_END: live

  with (app <$> newLive english (pure sampleDocs)) $
    describe "POST /reindex" $
      -- 「作り直しを受け付けて 202」
      it "accepts a rebuild with 202" $
        post "/reindex" ""
          `shouldRespondWith` [json|{"message": "reindexing started"}|]
            { matchStatus = 202 }

  -- ANCHOR: japanese
  -- 「日本語」
  describe "Japanese" $ do
    -- ANCHOR: bigramtest
    -- 「2文字ずつに切る。英数字は単語のまま」
    it "cuts Japanese into bigrams, and keeps words" $
      bigramTokenize "HP 30のスライム"
        `shouldBe` map Token ["hp", "30", "のス", "スラ", "ライ", "イム"]
    -- ANCHOR_END: bigramtest

    -- 「門番の単語の数は、かたまりで数える（12字の日本語も通る）」
    it "lets a long Japanese phrase through the gate" $
      fmap queryText (parseSearchQuery japanese "金貨の山の上で眠っている")
        `shouldBe` Right "金貨の山の上で眠っている"

    -- 「抜粋は、大文字と小文字を区別せず、長い語を先に囲む」
    it "marks words in an excerpt, ignoring case, longest first" $ do
      charSnippet 15 "hp" "スライムの HP は 30 だ"
        `shouldBe` "スライムの [HP] は 30 だ"
      charSnippet 15 "ドラ ドラゴン ドラゴン" "赤いドラゴン"
        `shouldBe` "赤い[ドラゴン]"

    -- 「抜粋の語は、切るときと同じかたまり（読点で区切っても囲む）」
    it "takes the words of an excerpt the way it cuts" $
      charSnippet 15 "ドラゴン、金貨" "金貨を守るドラゴン"
        `shouldBe` "[金貨]を守る[ドラゴン]"

    -- 「日本語の文書を検索できる」
    it "searches Japanese documents" $ do
      docs <- readDocuments "samples/docs-ja"
      let index = buildIndexWith japanese docs
      map hitTitle (searchWith japanese index "ドラゴン 金貨")
        `shouldBe` ["レッドドラゴン"]

    -- 「保存したインデックスは、トークナイザーを覚えている」
    it "a saved index remembers its tokenizer" $
      withSystemTempDirectory "minisearch" $ \tmp -> do
        docs <- readDocuments "samples/docs-ja"
        let path = tmp </> "index-ja.bin"
        saveIndex path japanese (buildIndexWith japanese docs)
        loaded <- loadIndex path
        fmap (tokenizerName . fst) loaded `shouldBe` Right "ja"
  -- ANCHOR_END: japanese

  -- ANCHOR: config
  -- 「設定」
  describe "loadConfig" $ do
    -- 「何もなければ、決まった値」
    it "uses the defaults" $
      fmap (\c -> (configDocs c, configPort c, name c)) (loadConfig [])
        `shouldBe` Right ("samples/docs", 8080, "en")

    -- 「まちがった値は、起動のときに断る」
    it "refuses a bad port and a bad language" $ do
      fmap name (loadConfig [("PORT", "http")])
        `shouldBe` Left "PORT must be 1 to 65535: http"
      fmap name (loadConfig [("PORT", "0x1F90")])
        `shouldBe` Left "PORT must be 1 to 65535: 0x1F90"
      fmap name (loadConfig [("MINISEARCH_LANG", "fr")])
        `shouldBe` Left "MINISEARCH_LANG must be one of en, ja: fr"
  -- ANCHOR_END: config

  -- ANCHOR: arch
  -- 「設計の決まり」
  describe "architecture" $ do
    -- 「純粋な核は、外の世界に触れるモジュールを import しない」
    it "the pure core imports nothing that touches the outside" $ do
      problems <- concat <$> mapM importsOutside coreModules
      problems `shouldBe` []

    -- 「核が import する自分たちのモジュールは、核だけ」
    it "the core imports only core modules of ours" $ do
      problems <- concat <$> mapM importsShell coreModules
      problems `shouldBe` []
  -- ANCHOR_END: arch

  -- 「トレーニング」
  describe "answers (architecture)" $ do
    -- 「1文字の問い合わせも当たる」（ステップ1）
    it "japaneseWithUnigrams finds a one-character query" $ do
      docs <- readDocuments "samples/docs-ja"
      let plain = buildIndexWith japanese docs
          both  = buildIndexWith japaneseWithUnigrams docs
      ( length (searchWith japanese plain "炎")
        , length (searchWith japaneseWithUnigrams both "炎") )
        `shouldBe` (0, 4)

    -- 「1文字ずつにするのは日本語だけ（HP や 30 は分けない）」
    it "unigramsToo splits only Japanese characters" $
      filter (`elem` map Token ["h", "p", "3", "0"])
             (unigramsToo "HP 30のスライム")
        `shouldBe` []

    -- 「Debug.Trace も核に入っていない」（ステップ3）
    it "the core does not use Debug.Trace" $ do
      problems <- concat <$> mapM (importsAnyOf outsideModulesWithTrace)
                                  coreModules
      problems `shouldBe` []

    -- 「複数形も同じ単語に」（ステップ2）
    it "englishPlural treats dragons as dragon" $
      cut englishPlural "Two dragons and a dress"
        `shouldBe` [Token "two", Token "dragon", Token "dress"]

  -- 「トレーニング」
  describe "answers" $ do
    -- ANCHOR: answer1
    -- 「合わせ方の順番によらない（結合法則）」（トレーニングのステップ1）
    it "merging is associative" $
      property $ forAll genDocs $ \docs ->
        let (a, rest) = splitAt 2 docs
            (b, c)    = splitAt 2 rest
            ia = buildIndex a
            ib = buildIndex b
            ic = buildIndex c
        in (ia <> ib) <> ic === ia <> (ib <> ic)

    -- 「空のインデックスは、何も変えない（単位元）」
    it "mempty changes nothing" $
      property $ forAll genDocs $ \docs ->
        let i = buildIndex docs
        in (mempty <> i === i) .&&. (i <> mempty === i)
    -- ANCHOR_END: answer1

    -- 「保存して読み戻すと、同じインデックスになる」
    it "an index survives a round trip through JSON" $
      property $ forAll genDocs $ \docs ->
        let index = buildIndex docs
        in decode (encode index) === Just index
