-- ANCHOR: all
-- ANCHOR: imports
{-# LANGUAGE OverloadedRecordDot #-}
-- 🚪 A tiny way in from the command line. It knows the window and the
--    views; it does not know where the cards are kept.
-- コマンドからの小さな入り口。窓口と見せ方は知っている。
-- カードがどこにしまわれているかは、知らない
module Main (main) where

import Control.Monad (forM_, unless, void)
import Data.ByteString.Lazy qualified as LBS
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as T
import System.Environment (getArgs, lookupEnv)
import System.Exit (die, exitFailure)
import System.FilePath (takeBaseName)
import System.IO (BufferMode (..), hSetBuffering, hSetEncoding, stderr,
                  stdout, utf8)
import Data.String (fromString)
import Text.Read (readMaybe)
import Data.Char (isDigit)

-- HTTPS for openBD and the なろう小説API
-- openBD となろう小説API のための HTTPS
import Network.HTTP.Client.TLS (newTlsManager)

-- plain HTTP for the members' windows on the LAN
-- LAN のメンバーの窓口には、ふつうの HTTP で
import Network.HTTP.Client (defaultManagerSettings, newManager)

-- the clock, and the HTTP server for the API
-- 時計と、API のための HTTP サーバー
import Data.Time (getCurrentTime)
import Network.Wai.Handler.Warp qualified as Warp

import Tsundoku.Card (Card (..))
import Tsundoku.Custom.Form (explain)
import Tsundoku.Deploy (Settings (..), readSettings, retryOpen, webSite)
import Tsundoku.Examples
import Tsundoku.Html.Server (localNames, localOnly, siteApp)
import Tsundoku.Import
import Tsundoku.Import.Isbn
import Tsundoku.Import.Narou
import Tsundoku.Import.OpenBd
import Tsundoku.Import.Sample
import Tsundoku.Import.Types
import Tsundoku.Mcp.Tools (Mode (..), shelfTools)
import Tsundoku.Mcp.Wire (serveStdio)
import Tsundoku.Progress.Bar (cardSummary, showAmount)
import Tsundoku.Rating
import Tsundoku.Reading.Labels (stateLabel)
import Tsundoku.Review (Month (..), MonthStat (..), monthly, tagCloud, toCsv,
                        toMarkdown)
import Tsundoku.Search
import Tsundoku.Gather.Ask (readMembers)
import Tsundoku.Gather.Examples (clubCards, putCard)
import Tsundoku.Gather.Server (Gatherer (..), gatherApp)
import Tsundoku.Share (shownNames)
import Tsundoku.Share.Server (shareApp)
import Tsundoku.Shelf
import Tsundoku.Shelf.Config
import Tsundoku.Shelf.Sqlite (backupSqlite)
import Tsundoku.Toc.Outline (outline)
import Tsundoku.Types
-- ANCHOR_END: imports

-- ANCHOR: main
-- 🚪 TSUNDOKU_DB chooses the store (SQLite's tsundoku.db if unset).
-- TSUNDOKU_DB でしまう場所を選ぶ（なければ SQLite の tsundoku.db）
main :: IO ()
main = do
  hSetEncoding stdout utf8
  hSetEncoding stderr utf8
  -- a line at a time even with no terminal (in a container, stdout is
  -- not one): "serving the shelf…" shows in docker compose logs at once
  -- 端末がなくても1行ずつ書く（コンテナの中の標準出力は端末ではない）。
  -- 「serving the shelf…」が、すぐ docker compose logs に出る
  hSetBuffering stdout LineBuffering
  -- ANCHOR: settings
  settings <- readSettings
  config   <- either die pure (parseStoreConfig settings.store)
  args     <- getArgs
  case args of
    ["samples"]    -> writeSamples
    ["backup", to] -> backupInto config to
    -- ANCHOR: gatherArgs
    ["gather", file]       -> gatherShelves settings file 8100
    ["gather", file, port] -> maybe (die usage) (gatherShelves settings file)
                                    (readPort port)
    -- ANCHOR_END: gatherArgs
    _              -> retryOpen 10 2000000 (withShelf config) $ \shelf ->
     case args of
  -- ANCHOR_END: settings
      ["add-examples"]   -> addExamples shelf
      -- ANCHOR: clubArgs
      ["add-club-examples", who] ->
        maybe (die ("no such member: " <> who)) (mapM_ (putCard shelf))
              (lookup (T.pack who) clubCards)
      -- ANCHOR_END: clubArgs
      ["list"]           -> listShelf shelf
      ["find", typed]    -> findCards shelf (T.pack typed)
      ["import", path]   -> importInto shelf path
      ["isbn", typed]    -> isbnInto shelf (T.pack typed)
      ["updates"]        -> checkUpdates shelf
      "search" : typed   -> searchShelf shelf (T.pack (unwords typed))
      -- ANCHOR: serveArgs
      ["serve"]          -> serveShelf settings shelf 8080
      ["serve", port]    -> maybe (die usage) (serveShelf settings shelf)
                                  (readPort port)
      -- ANCHOR_END: serveArgs
      -- ANCHOR: shareArgs
      ["share"]          -> shareShelf settings shelf 8090
      ["share", port]    -> maybe (die usage) (shareShelf settings shelf)
                                  (readPort port)
      -- ANCHOR_END: shareArgs
      -- ANCHOR: mcpArgs
      "mcp" : opts       -> maybe (die usage) (`serveMcp` shelf) (mcpMode opts)
      -- ANCHOR_END: mcpArgs
      -- ANCHOR: exportArgs
      ["export", "md"]   -> shelf.works.listCards >>= T.putStr . toMarkdown
      ["export", "csv"]  -> shelf.works.listCards >>= T.putStr . toCsv
      ["stats"]          -> showStats shelf
      -- ANCHOR_END: exportArgs
      _                  -> die usage
  where
    usage = unlines
      [ "usage: shelf add-examples | shelf add-club-examples MEMBER"
      , "       shelf list | shelf find SEARCH"
      , "       shelf samples | shelf import FILE | shelf isbn ISBN"
      , "       shelf updates | shelf search WORDS..."
      , "       shelf serve [PORT] | shelf share [PORT]"
      , "       shelf gather MEMBERS-FILE [PORT]"
      , "       shelf mcp [--read-only]"
      , "       shelf export md|csv | shelf stats | shelf backup FILE" ]

-- 📚 Put five works on the shelf, through the window only: first what
--    the library defined, then the works and what I wrote on them.
-- 作品を5つ、本棚に置く。窓口だけを通して：まず図書室が決めたもの、
-- それから作品と、そこに書いたもの
addExamples :: Shelf -> IO ()
addExamples shelf = do
  mapM_ shelf.custom.defineAttr (libraryAttrs ++ [ncodeDef, publisherDef])
  mapM_ shelf.custom.defineFlow libraryFlows
  dragon <- shelf.works.addWork dragonBook
  void (shelf.reading.applyEvent dragon Start)
  forM_ (notes dragonCard) (shelf.reading.addNote dragon)
  forM_ (parse FiveStars "★4.5") (shelf.reading.rate dragon)
  void (shelf.custom.editAttrs dragon dragonForm)
  void (shelf.custom.moveFlow dragon "貸し出し" "本棚にある")
  serial <- shelf.works.addWork librarianSerial
  void (shelf.reading.applyEvent serial Start)
  forM_ (parse FiveStars "★5") (shelf.reading.rate serial)
  void (shelf.custom.editAttrs serial librarianForm)
  void (shelf.custom.moveFlow serial "連載の状態" "連載中")
  void (shelf.custom.editAttrs serial (Map.singleton "Nコード" "n0000xx"))
  copyist <- shelf.works.addWork copyistSerial
  void (shelf.reading.applyEvent copyist Start)
  forM_ (parse FiveStars "★4") (shelf.reading.rate copyist)
  void (shelf.custom.editAttrs copyist copyistForm)
  void (shelf.custom.moveFlow copyist "連載の状態" "連載中")
  void (shelf.custom.moveFlow copyist "連載の状態" "休止")
  void (shelf.custom.editAttrs copyist (Map.singleton "Nコード" "n0000yy"))
  film <- shelf.works.addWork lastDragonFilm
  void (shelf.reading.applyEvent film Start)
  void (shelf.reading.applyEvent film Finish)
  void (shelf.works.addWork dungeonGame)
  putStrLn "added 5 works"

-- 📋 One line for each card.
-- カード1枚に1行
listShelf :: Shelf -> IO ()
listShelf shelf = do
  cards <- shelf.works.listCards
  mapM_ (T.putStrLn . cardLine) cards

-- 🔎 The cards a search finds, or why it could not search.
-- 絞り込みで見つかったカード。絞り込めなければ、その理由
findCards :: Shelf -> Text -> IO ()
findCards shelf typed = do
  found <- shelf.custom.findCards typed
  case found of
    Left why    -> refuse why
    Right cards -> mapM_ (T.putStrLn . cardLine) cards

-- 🛑 Say why the core said no, and stop with exit code 1.
-- 核が断った理由を言って、終了コード 1 で止まる
refuse :: Mistake -> IO a
refuse why = do
  mapM_ (T.hPutStrLn stderr) (explain why)
  exitFailure

-- 📋 A card in one line: number, state, rating, and title.
-- カードを1行に：番号、状態、評価、題
cardLine :: (WorkId, Card) -> Text
cardLine (WorkId n, card) = T.intercalate "  "
  [ T.pack (show n) <> "."
  , stateLabel (reading card)
  , maybe "  -  " (render FiveStars) (rating card)
  , title (work card)
  ]
-- ANCHOR_END: main

-- ANCHOR: import
-- 📚 Write the sample books into this folder, to try `import` on.
-- 見本の本を、このフォルダーに書き出す（import を試すため）
writeSamples :: IO ()
writeSamples = do
  LBS.writeFile "dragon.epub"  sampleEpub
  LBS.writeFile "dragon2.epub" sampleEpub2
  LBS.writeFile "alice.pdf"    samplePdf
  LBS.writeFile "plain.pdf"    (pdfBook False)
  putStrLn "wrote dragon.epub, dragon2.epub, alice.pdf, plain.pdf"

-- 📥 Take in an EPUB or a PDF, and put it on the shelf. What we could
--    not take in goes to the standard error; it does not stop us.
-- EPUB か PDF を取り込んで、本棚に置く。取り込めなかったことは標準
-- エラーへ。それで止まりはしない
importInto :: Shelf -> FilePath -> IO ()
importInto shelf path = do
  result <- importFile path
  got    <- either stop pure result
  mapM_ (T.hPutStrLn stderr . explainImport) (missed got)
  wid    <- shelveBook shelf (T.pack (takeBaseName path)) (draft got)
  added shelf wid

-- 🔢 Look up an ISBN on openBD, and put the book on the shelf.
--    TSUNDOKU_OPENBD can point somewhere else (to try without the
--    network, for example).
-- ISBN を openBD で調べて、本を本棚に置く。TSUNDOKU_OPENBD で、聞く先を
-- 変えられる（ネットなしで試すときなど）
isbnInto :: Shelf -> Text -> IO ()
isbnInto shelf typed = do
  asked   <- either (stop . BadIsbn) pure (parseIsbn typed)
  base    <- fromMaybe openBd <$> lookupEnv "TSUNDOKU_OPENBD"
  manager <- newTlsManager
  book    <- either stop pure =<< fetchBook manager base asked
  let got = bookDraft book
  mapM_ (T.hPutStrLn stderr . explainImport) (missed got)
  wid     <- shelf.works.addWork (bookWork (isbnText asked) (draft got))
  added shelf wid
  keepPublisher shelf wid (publisher book)

-- 🔔 Ask the なろう小説API about every serial with an Nコード, in one
--    go, and grow the tables of the ones with new episodes.
-- Nコードのある連載の全部を、なろう小説API に1回で聞き、新しい話が出た
-- ものの目次を育てる
checkUpdates :: Shelf -> IO ()
checkUpdates shelf = do
  serials <- narouSerials <$> shelf.works.listCards
  if null serials
    -- nothing to ask about: do not go out at all
    -- 聞くものがない：外へは行かない
    then T.putStrLn "Nコードのある連載はありません"
    else do
      base    <- fromMaybe narou <$> lookupEnv "TSUNDOKU_NAROU"
      manager <- newTlsManager
      let codes = [ code | (_, code, _) <- serials ]
      found   <- either stop pure =<< fetchNovels manager base codes
      forM_ (updatesFor found serials) $ \(wid, answer) -> case answer of
        Left why          -> T.hPutStrLn stderr (explainImport why)
        Right (novel, 0)  ->
          T.putStrLn (novelTitle novel <> "：新しい話はありません")
        Right (novel, n)  -> do
          grown <- shelf.intake.addEpisodes wid n
          case grown of
            Left why -> mapM_ (T.hPutStrLn stderr) (explain why)
            Right () -> T.putStrLn (novelTitle novel <> "：新しく "
                                    <> T.pack (show n) <> "話")

-- 📗 Show a work just put on the shelf: its line and its table.
-- 本棚に置いたばかりの作品を見せる：その1行と目次
added :: Shelf -> WorkId -> IO ()
added shelf wid = do
  found <- shelf.works.getCard wid
  forM_ found $ \card -> do
    T.putStrLn ("added " <> cardLine (wid, card))
    forM_ (cardSummary 10 card) T.putStrLn
    case contents (work card) of
      Book toc -> forM_ (outline toc) $ \(depth, entry) ->
        T.putStrLn (T.replicate (2 * depth + 2) " " <> heading entry
                    <> "  " <> showAmount (size entry))
      _        -> pure ()

-- 🏢 Keep the publisher openBD told us, in the attribute 「出版社」. If
--    the shelf does not have that attribute yet, define it first.
-- openBD が教えてくれた出版社を、属性「出版社」に書いておく。本棚に、
-- まだその属性がなければ、先に決める
keepPublisher :: Shelf -> WorkId -> Text -> IO ()
keepPublisher shelf wid name
  | T.null name = pure ()
  | otherwise   = do
      schema <- shelf.custom.getSchema
      let known = map attrName (attrDefs schema)
      unless (attrName publisherDef `elem` known)
        (void (shelf.custom.defineAttr publisherDef))
      kept <- shelf.custom.editAttrs wid (Map.singleton (attrName publisherDef) name)
      case kept of
        Left why -> mapM_ (T.hPutStrLn stderr) (explain why)
        Right () -> T.putStrLn ("  出版社：" <> name)

-- 🛑 Say what went wrong, and stop with exit code 1.
-- 何がまずかったかを言って、終了コード 1 で止まる
stop :: ImportProblem -> IO a
stop why = do
  T.hPutStrLn stderr (explainImport why)
  exitFailure
-- ANCHOR_END: import

-- ANCHOR: search
-- 🔎 What a search found, two lines for each hit.
-- 探して見つかったもの。1件を2行で
searchShelf :: Shelf -> Text -> IO ()
searchShelf shelf typed = do
  found <- shelf.inside.searchText typed
  case found of
    Left why   -> refuse why
    Right []   -> T.putStrLn "見つかりませんでした"
    Right hits -> mapM_ (mapM_ T.putStrLn . hitLines) hits

-- 🔦 A hit: the work (its number and title), the trail down to the
--    entry, and the place; then the snippet, with the words in 【】.
-- ヒット1件：作品（番号と題）と、項目までの道順と、場所。それから
-- 抜き出し。探した語は【】で囲む
hitLines :: Hit -> [Text]
hitLines hit =
  [ number <> ". " <> T.intercalate " > " (hitTitle hit : trail hit)
      <> "（" <> placeLabel (place hit) <> "）"
  , "  " <> T.concat (map showPiece (snippet hit))
  ]
  where
    WorkId n = hitWork hit
    number   = T.pack (show n)
    showPiece (Plain t) = t
    showPiece (Match t) = "【" <> t <> "】"

-- 🏷️ How the command line names a place.
-- コマンドの画面での、場所の呼び方
placeLabel :: Place -> Text
placeLabel found = case found of
  InTitle        -> "題"
  InCreator      -> "作者"
  InHeading _    -> "見出し"
  InNote _ False -> "感想"
  InNote _ True  -> "感想・ネタバレ"
  InText _       -> "本文"
-- ANCHOR_END: search

-- ANCHOR: mcp
-- 🤖 Serve the shelf to an AI over MCP (JSON-RPC on stdin and stdout).
--    With --read-only, the AI gets only the tools that look.
-- 本棚を MCP で AI に出す（標準入力と標準出力の JSON-RPC）。
-- --read-only なら、AI がもらうのは見る道具だけ
serveMcp :: Mode -> Shelf -> IO ()
serveMcp mode shelf =
  serveStdio "tsundoku" (shelfTools mode getCurrentTime shelf)

-- 🔐 The mode from the options: nothing, or --read-only.
-- オプションからモードを：なにもなしか、--read-only
mcpMode :: [String] -> Maybe Mode
mcpMode opts = case opts of
  []              -> Just ReadWrite
  ["--read-only"] -> Just ReadOnly
  _               -> Nothing
-- ANCHOR_END: mcp

-- ANCHOR: stats
-- 📊 The statistics in the terminal: month by month, and the tags.
-- 端末で統計を：月ごとと、タグ
showStats :: Shelf -> IO ()
showStats shelf = do
  cards <- map snd <$> shelf.works.listCards
  forM_ (Map.toList (monthly cards)) $ \(Month y m, MonthStat n (Pages p)) ->
    T.putStrLn (T.pack (show y) <> "-" <> T.justifyRight 2 '0' (T.pack (show m))
                <> "  " <> T.pack (show n)
                <> "冊  " <> T.pack (show p) <> "ページ")
  T.putStrLn (T.unwords [ "#" <> t <> "(" <> T.pack (show k) <> ")"
                        | (t, k) <- tagCloud cards ])
-- ANCHOR_END: stats

-- ANCHOR: backupInto
-- 💾 Copy the shelf into a file. SQLite only: for PostgreSQL, pg_dump.
-- 本棚をファイルに写す。SQLite だけ。PostgreSQL なら pg_dump で
backupInto :: StoreConfig -> FilePath -> IO ()
backupInto config to = case config of
  UseSqlite path -> do
    backupSqlite path to
    putStrLn ("copied the shelf into " <> to)
  UsePostgres _  -> die "for PostgreSQL, use pg_dump (see the chapter)"
  UseMemory      -> die "a shelf in memory has nothing to keep"
-- ANCHOR_END: backupInto

-- ANCHOR: serve
-- 🌐 Serve the shelf until stopped (Ctrl-C): the pages at /, the JSON
--    API at /api. Only this machine may come in (127.0.0.1).
--    TSUNDOKU_RATING chooses how ratings look (stars if unset).
-- 本棚を出す。止めるまで（Ctrl-C）：ページは / に、JSON の API は /api に。
-- 入ってこられるのは、このマシンだけ（127.0.0.1）。
-- TSUNDOKU_RATING で評価の見せ方を選ぶ（なければ ★）
serveShelf :: Settings -> Shelf -> Int -> IO ()
serveShelf chosen shelf port = do
  setting <- fromMaybe "stars" <$> lookupEnv "TSUNDOKU_RATING"
  style   <- maybe (die ("unknown TSUNDOKU_RATING: " <> setting)) pure
                   (lookup setting ratingStyles)
  putStrLn ("serving the shelf on http://localhost:" <> show port)
  -- the React screen if TSUNDOKU_WEB names its folder, else htmx
  -- TSUNDOKU_WEB がフォルダーを言えば React の画面、なければ htmx
  let site = case chosen.web of
        Just folder -> webSite folder getCurrentTime shelf
        Nothing     -> siteApp style getCurrentTime shelf
  Warp.runSettings settings (localOnly names site)
  where
    -- the other containers of compose call the shelf by its
    --   service name (tui: http://shelf:8080/api)
    -- compose のほかのコンテナは、サービスの名前で呼ぶ
    names    = "shelf" : localNames
    settings = Warp.setHost (fromString chosen.host)
                 (Warp.setPort port Warp.defaultSettings)

-- ANCHOR: share
-- 👀 Open the window for others until stopped (Ctrl-C): only GET, at
--    /works. It is handed glance shelf, so it cannot change the shelf.
--    TSUNDOKU_SHARE names the attributes and states it may show
--    ("推し度,形"); none if unset.
-- ほかの人のための窓口を開く。止めるまで（Ctrl-C）。GET だけで、/works に。
-- 渡すのは glance shelf なので、本棚を変えられない。TSUNDOKU_SHARE は、
-- 見せてよい属性と状態の名前（"推し度,形"）。なければ、何も見せない
shareShelf :: Settings -> Shelf -> Int -> IO ()
shareShelf chosen shelf port = do
  setting <- maybe "" T.pack <$> lookupEnv "TSUNDOKU_SHARE"
  putStrLn ("sharing the shelf, read only, on http://localhost:" <> show port)
  Warp.runSettings (shareSettings chosen.host port)
                   (shareApp (shownNames setting) (glance shelf))
-- ⏱️ warp's settings for the window: the address and the port, and a
--    short wait for a slow client (10 seconds, not warp's 30). A client
--    that sends its request a byte at a time does not keep a connection
--    for long.
-- 窓口のための warp の設定：住所とポート、それに、遅いクライアントを待つ
-- 時間を短く（warp の 30 秒ではなく 10 秒）。要求を1バイトずつ送ってくる
-- クライアントに、接続を長く握らせない
shareSettings :: String -> Int -> Warp.Settings
shareSettings host port =
  Warp.setTimeout 10 (Warp.setHost (fromString host)
                        (Warp.setPort port Warp.defaultSettings))
-- ANCHOR_END: share

-- ANCHOR: gather
-- 🧺 Gather the members' read-only windows until stopped (Ctrl-C). The
--    file says who they are; each shelf gets 2 seconds to answer. It
--    needs no shelf of its own, so it opens none.
-- メンバーの読むだけの窓口を集める。止めるまで（Ctrl-C）。だれかは
-- ファイルが言う。本棚ごとに、答えるのを 2 秒待つ。自分の本棚は要らない
-- ので、開かない
gatherShelves :: Settings -> FilePath -> Int -> IO ()
gatherShelves chosen file port = do
  text <- T.readFile file
  members <- either (die . T.unpack . T.unlines) pure (readMembers text)
  manager <- newManager defaultManagerSettings
  putStrLn ("gathering " <> show (length members)
            <> " shelves on http://localhost:" <> show port)
  let gatherer = Gatherer { members = members, manager = manager
                          , limit = 2000000 }
  Warp.runSettings (shareSettings chosen.host port) (gatherApp gatherer)
-- ANCHOR_END: gather

-- ⭐ The names of the rating styles, for TSUNDOKU_RATING.
-- 評価の見せ方の名前（TSUNDOKU_RATING のため）
ratingStyles :: [(String, RatingStyle)]
ratingStyles =
  [ ("hundred", Hundred)
  , ("stars",   FiveStars)
  , ("ten",     OutOfTen NoDecimals)
  , ("ten.1",   OutOfTen OneDecimal) ]

-- 🔌 A port: digits only, 1 to 65535. readMaybe alone takes "0x1F90" as
--    8080, and wraps a number too big for Int around to another one.
-- ポート：数字だけで、1〜65535。readMaybe だけだと "0x1F90" を 8080 と読み、
-- Int に入らない数を、輪を回して別の数にする
readPort :: String -> Maybe Int
readPort s
  | not (null s), all isDigit s, length s <= 5
  , Just n <- readMaybe s, n >= 1, n <= 65535 = Just n
  | otherwise                                 = Nothing
-- ANCHOR_END: serve

-- ANCHOR_END: all
