-- ANCHOR: all
-- ANCHOR: header
-- | The client of the window opened to others, made from the same type.
--   The next chapter asks many shelves through this.
-- ほかの人に開く窓口のクライアント。同じ型から作る。次の章は、これを
-- 通して、いくつもの本棚に聞く
module Tsundoku.Share.Client
  ( shareClient
  ) where

import Servant.Client (AsClientT, ClientM, client)

import Tsundoku.Share.Routes
-- ANCHOR_END: header

-- ANCHOR: client
-- 📞 shareClient.works asks for the list; shareClient.work key read
--    finished asks for one work. Only GET: there is nothing else to ask.
-- shareClient.works は一覧を、shareClient.work 鍵 読んだ鍵 読み終えたか は
-- 作品1つを聞く。GET だけ：ほかに聞けるものはない
shareClient :: ShareRoutes (AsClientT ClientM)
shareClient = client shareApi
-- ANCHOR_END: client
-- ANCHOR_END: all
