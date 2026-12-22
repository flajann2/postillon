{-# LANGUAGE OverloadedStrings #-}

-- | Raw ZeroMQ dealer for zmq-router.
--
--   usage: zmq-dealer <uniqueID>
module Main (main) where

import Data.ByteString.Char8 (pack, unpack)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (BufferMode(..), hPutStrLn, hSetBuffering, stderr, stdout)
import System.ZMQ4

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  args <- getArgs
  uniqID <- case args of
    [u] -> pure u
    _   -> do
      hPutStrLn stderr "usage: zmq-dealer <uniqueID>"
      exitFailure
  withContext $ \ctx ->
    withSocket ctx Dealer $ \dealer -> do
      setIdentity (restrict (pack uniqID)) dealer
      connect dealer "tcp://localhost:5555"

      -- Send initial message so the router learns our identity
      send dealer [] $ pack $ "Hello from " <> uniqID

      -- Receive loop
      let recvLooper :: Int -> IO ()
          recvLooper i = do
            response <- receive dealer
            case unpack response of
              "ACK"   -> putStrLn "Server acknowledged" >> recvLooper i
              "START" -> do
                putStrLn $ "Starting data transmission " <> show i <> "..."
                send dealer [] $ pack $ "PAYLOAD(" <> uniqID <> "): " <> show i
                recvLooper $ i + 1
              _       -> putStrLn ("Received: " <> unpack response) >> recvLooper i
      recvLooper 0
