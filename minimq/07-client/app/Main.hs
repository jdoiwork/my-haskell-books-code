-- | The minimq server, with a journal and a supervised acceptor.
-- minimq のサーバー。ジャーナルつきで、受付係は監督役の下で動く
module Main (main) where

import MiniMq.Net.Server
import MiniMq.Team.Supervisor

-- ANCHOR: main
main :: IO ()
main = withEnv (Just "minimq.journal") $ \env -> do
  server <- listenOn 5673
  -- 「minimq：5673 番で待っています（ジャーナルは minimq.journal）」
  putStrLn "minimq: listening on 127.0.0.1:5673 (journal: minimq.journal)"
  withGuests $ \welcome -> supervise Plan
    { strategy  = OneForOne
    , intensity = Intensity { restarts = 5, seconds = 10 }
    , children  = [Child "acceptor" (acceptLoop env server welcome)]
    }
-- ANCHOR_END: main
