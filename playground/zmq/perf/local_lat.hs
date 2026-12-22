-- | Latency test, echo side. Start this first, then zmq-remote-lat.
--
--   usage: zmq-local-lat <bind-to> <message-size> <roundtrip-count>
--   e.g.   zmq-local-lat tcp://*:5558 1024 10000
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
  (bindTo, size, rounds) <- case args of
    [b, s, r] -> pure (b, read s, read r)
    _         -> hPutStrLn stderr usage >> exitFailure
  runZMQ $ do
    s <- socket Rep
    bind s bindTo
    replicateM_ rounds $ do
      msg <- receive s
      when (SB.length msg /= size) $
        error "message of incorrect size received"
      send s [] msg

usage :: String
usage = "usage: zmq-local-lat <bind-to> <message-size> <roundtrip-count>"
