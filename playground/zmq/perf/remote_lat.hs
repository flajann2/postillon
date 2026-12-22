-- | Latency test, timing side. Start zmq-local-lat first.
--
--   usage: zmq-remote-lat <connect-to> <message-size> <roundtrip-count>
--   e.g.   zmq-remote-lat tcp://localhost:5558 1024 10000
module Main (main) where

import Control.Monad
import qualified Data.ByteString as SB
import GHC.Clock (getMonotonicTime)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO
import System.ZMQ4.Monadic
import Text.Printf (printf)

main :: IO ()
main = do
  args <- getArgs
  (connTo, size, rounds) <- case args of
    [c, s, r] -> pure (c, read s, read r :: Int)
    _         -> hPutStrLn stderr usage >> exitFailure
  let message = SB.replicate size 0x65
  runZMQ $ do
    s <- socket Req
    connect s connTo
    start <- liftIO getMonotonicTime
    replicateM_ rounds $ do
      send s [] message
      msg' <- receive s
      when (SB.length msg' /= size) $
        error "message of incorrect size received"
    end <- liftIO getMonotonicTime
    let total = end - start
    liftIO $ do
      printf "message size: %d [B]\n" size
      printf "roundtrip count: %d\n" rounds
      printf "total time: %.3f [s]\n" total
      printf "average latency: %.3f [us]\n" (total / fromIntegral rounds / 2 * 1e6)

usage :: String
usage = "usage: zmq-remote-lat <connect-to> <message-size> <roundtrip-count>"
