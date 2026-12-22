{-# LANGUAGE OverloadedStrings #-}

-- | ZeroMQ PAIR server for zmq-pair-client.
--
--   usage: zmq-pair-server
module Main (main) where

import Control.Concurrent (threadDelay)
import Control.Exception (bracket)
import qualified Data.ByteString.Char8 as C8
import System.IO (BufferMode(..), hSetBuffering, stdout)
import System.ZMQ4

withContext' :: (Context -> IO a) -> IO a
withContext' = bracket context term

setupSocket :: Context -> IO (Socket Pair)
setupSocket ctx = do
  sock <- socket ctx Pair
  bind sock "tcp://*:5555"
  putStrLn "Server listening on port 5555"
  return sock

processMessage :: Socket Pair -> Int -> IO ()
processMessage sock i = do
  msg <- receive sock
  putStrLn $ "Received: " ++ show msg
  send sock [] $ C8.pack $ "Hello from server: " <> show i
  putStrLn "Sent response to client"

main :: IO ()
main = withContext' $ \ctx -> do
  hSetBuffering stdout LineBuffering
  sock <- setupSocket ctx
  let serverLoop i = do
        processMessage sock i
        threadDelay 10000  -- 10 ms, prevents a tight loop
        serverLoop (i + 1)
  serverLoop (0 :: Int)
