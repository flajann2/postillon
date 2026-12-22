-- | Throughput test, receiving side. Start this first, then zmq-remote-thr.
--
--   usage: zmq-local-thr <bind-to> <message-size> <message-count>
--   e.g.   zmq-local-thr tcp://*:5557 1024 100000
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
  (bindTo, size, count) <- case args of
    [b, s, c] -> pure (b, read s, read c)
    _         -> hPutStrLn stderr usage >> exitFailure
  runZMQ $ do
    -- PULL rather than SUB: no slow-joiner message loss, so the
    -- count always matches what remote_thr sends.
    s <- socket Pull
    bind s bindTo
    receive' s size                 -- first message starts the clock
    start <- liftIO getMonotonicTime
    replicateM_ (count - 1) (receive' s size)
    end <- liftIO getMonotonicTime
    liftIO $ printStat (end - start) size count
  where
    receive' s sz = do
      msg <- receive s
      when (SB.length msg /= sz) $
        error "message of incorrect size received"

printStat :: Double -> Int -> Int -> IO ()
printStat elapsed size count = do
  let through = fromIntegral (count - 1) / elapsed
      mbits   = through * fromIntegral size * 8 / 1000000
  printf "message size: %d [B]\n" size
  printf "message count: %d\n" count
  printf "mean throughput: %.3f [msg/s]\n" through
  printf "mean throughput: %.3f [Mb/s]\n" mbits

usage :: String
usage = "usage: zmq-local-thr <bind-to> <message-size> <message-count>"
