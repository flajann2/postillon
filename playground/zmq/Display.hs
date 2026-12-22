-- | Chat subscriber: prints everything published by zmq-prompt instances.
--
--   usage: zmq-display <address> [<address> ...]
--   e.g.   zmq-display tcp://localhost:5556
module Main (main) where

import Control.Monad
import qualified Data.ByteString.Char8 as CS
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO
import System.ZMQ4.Monadic

main :: IO ()
main = do
  args <- getArgs
  when (null args) $ do
    hPutStrLn stderr "usage: zmq-display <address> [<address> ...]"
    exitFailure
  runZMQ $ do
    sub <- socket Sub
    subscribe sub CS.empty
    mapM_ (connect sub) args
    forever $ do
      receive sub >>= liftIO . CS.putStrLn
      liftIO $ hFlush stdout
