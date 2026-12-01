-- ANCHOR: all
-- | Training: answer "nothing changed" (304) to a client that already
--   has this answer. The ETag is made from the body; the client sends it
--   back in If-None-Match.
-- トレーニング：この答えをもう持っているクライアントには、「変わって
-- いない」（304）と答える。ETag は本体から作り、クライアントは
-- If-None-Match で送り返す
module ShelfAnswers.Share.ETag (etagged, etagOf) where

import Data.ByteString (ByteString)
import Data.ByteString.Builder (toLazyByteString)
import Data.ByteString.Lazy qualified as LBS
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Network.HTTP.Types (hIfNoneMatch, methodGet, status200, status304)
import Network.Wai

import Tsundoku.Mcp.Toc (fnv1a)

-- 🏷️ The ETag of a body: FNV-1a over it, in quotes ("…" is how HTTP
--    writes an ETag).
-- 本体の ETag：本体の FNV-1a を、二重引用符でくるんだもの（HTTP の ETag は
-- そう書く）
etagOf :: LBS.ByteString -> ByteString
etagOf body = TE.encodeUtf8 ("\"" <> T.pack (show (fnv1a text)) <> "\"")
  where
    text = TE.decodeUtf8Lenient (LBS.toStrict body)

-- 🏷️ Give every 200 answer to a GET an ETag, and turn it into a 304
--    with no body when the client sent the same one.
-- GET への 200 の答えに ETag を付ける。クライアントが同じものを送って
-- きたら、本体のない 304 にする
etagged :: Middleware
etagged app request reply = app request $ \response ->
  if requestMethod request /= methodGet
       || responseStatus response /= status200
    then reply response
    else do
      body <- bodyOf response
      let tag     = etagOf body
          headers = ("ETag", tag) : responseHeaders response
      if lookup hIfNoneMatch (requestHeaders request) == Just tag
        then reply (responseLBS status304 [("ETag", tag)] "")
        else reply (responseLBS status200 headers body)

-- 📦 The whole body of an answer, read out of its stream.
-- 答えの本体の全部を、流れから読み出す
bodyOf :: Response -> IO LBS.ByteString
bodyOf response = do
  let (_, _, withBody) = responseToStream response
  chunks <- newIORef mempty
  withBody $ \streaming ->
    streaming (\chunk -> modifyIORef' chunks (<> chunk)) (pure ())
  toLazyByteString <$> readIORef chunks
-- ANCHOR_END: all
