{-# LANGUAGE OverloadedStrings #-}

-- | Raw ZeroMQ router: registers dealers, ACKs their messages and
--   broadcasts START to all of them every 0.1 s.
--
--   usage: zmq-router
module Main (main) where

import Control.Monad
import Data.ByteString.Char8 (unpack)
import Data.IORef
import Data.List.NonEmpty (NonEmpty(..))
import qualified Data.Set as Set
import GHC.Clock (getMonotonicTime)
import System.IO (BufferMode(..), hSetBuffering, stdout)
import System.ZMQ4

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  withContext $ \ctx ->
    withSocket ctx Router $ \router -> do
      bind router "tcp://*:5555"
      putStrLn "Router listening on port 5555"
      clients  <- newIORef Set.empty
      lastTick <- newIORef =<< getMonotonicTime
      -- One thread only: ZeroMQ sockets are not thread-safe, so the
      -- broadcast is driven by the poll timeout, not a second thread.
      forever $ do
        [ready] <- poll 100 [Sock router [In] Nothing]
        unless (null ready) $ do
          msg <- receiveMulti router
          case msg of
            [identity', content] -> do
              modifyIORef' clients (Set.insert identity')
              putStrLn $ "Received: " ++ unpack content
              sendMulti router (identity' :| ["ACK"])
            _ -> putStrLn "Invalid message format"
        now  <- getMonotonicTime
        prev <- readIORef lastTick
        when (now - prev >= 0.1) $ do
          writeIORef lastTick now
          cs <- readIORef clients
          mapM_ (\c -> sendMulti router (c :| ["START"])) (Set.toList cs)
