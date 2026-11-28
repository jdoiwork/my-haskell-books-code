-- ANCHOR: all
{-# LANGUAGE OverloadedStrings #-}
-- | minisearch-server: serve an index over HTTP.
-- minisearch-server：インデックスを HTTP で公開する。
module Main (main) where

import Network.Wai.Handler.Warp
  (Settings, defaultSettings, runSettings, setBeforeMainLoop, setHost,
   setPort)
import System.Environment (lookupEnv)
import System.Exit (die)

import MiniSearch.Files.Store (loadIndex)
import MiniSearch.Server.Api (app)

main :: IO ()
main = do
  -- The index file and the port can be set from outside.
  -- インデックスのファイルとポートは、外から指定できる
  path <- maybe "index.json" id <$> lookupEnv "MINISEARCH_INDEX"
  port <- maybe 8080 read <$> lookupEnv "PORT"
  loaded <- loadIndex path
  case loaded of
    Left err    -> die ("cannot read " <> path <> ": " <> err)
    Right index -> do
      -- Say "Listening" only after the port is open.
      -- ポートを開いてから「待っています」と言う
      let ready = setBeforeMainLoop
            -- 「http://localhost:8080 で待っています」
            (putStrLn ("Listening on http://localhost:" <> show port))
            (onlyThisMachine port)
      runSettings ready (app index)
-- 🔒 Listen on 127.0.0.1 only: other machines on the same network
--    cannot come in.
-- 127.0.0.1 だけで待つ。同じネットワークのほかの機械からは入れない
onlyThisMachine :: Int -> Settings
onlyThisMachine port = setHost "127.0.0.1" (setPort port defaultSettings)
-- ANCHOR_END: all
