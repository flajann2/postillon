-- | Throughput test, sending side. Start zmq-local-thr first.
--
--   usage: zmq-remote-thr <connect-to> <message-size> <message-count>
--   e.g.   zmq-remote-thr tcp://localhost:5557 1024 100000
module Main (main) where

import Control.Monad
import qualified Data.ByteString as SB
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO
import System.ZMQ4.Monadic

main :: IO ()
main = do
  args <- getArgs
  (connTo, size, count) <- case args of
    [c, s, n] -> pure (c, read s, read n)
    _         -> hPutStrLn stderr usage >> exitFailure
  let message = SB.replicate size 0x65
  -- PUSH waits for the peer and the context lingers until every
  -- message is delivered, so no sleep is needed before exiting.
  runZMQ $ do
    s <- socket Push
    connect s connTo
    replicateM_ count $ send s [] message

usage :: String
usage = "usage: zmq-remote-thr <connect-to> <message-size> <message-count>"
