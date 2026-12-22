-- | Chat publisher: reads lines and publishes them, prefixed by your name.
--   Pair it with one or more zmq-display subscribers.
--
--   usage: zmq-prompt <address> <username>
--   e.g.   zmq-prompt tcp://*:5556 fred
module Main (main) where

import Control.Monad (forever)
import qualified Data.ByteString.Char8 as CS
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO
import System.ZMQ4.Monadic

main :: IO ()
main = do
  args <- getArgs
  (addr, name) <- case args of
    [a, n] -> pure (a, n)
    _      -> do
      hPutStrLn stderr "usage: zmq-prompt <address> <username>"
      exitFailure
  let prefix = CS.pack (name <> ": ")
  putStrLn $ "addr: " <> addr <> " name: " <> name
  runZMQ $ do
    pub <- socket Pub
    bind pub addr
    forever $ do
      line <- liftIO promptLine
      send pub [] (prefix <> CS.pack line)
  where
    promptLine = do
      putStr ">> "
      hFlush stdout
      getLine
