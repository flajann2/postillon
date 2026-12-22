{-# LANGUAGE OverloadedStrings #-}

-- | ZeroMQ PAIR client for zmq-pair-server.
--
--   usage: zmq-pair-client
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
  connect sock "tcp://localhost:5555"
  putStrLn "Client connected to server"
  return sock

exchangeMessage :: Socket Pair -> Int -> IO ()
exchangeMessage sock i = do
  send sock [] $ C8.pack $ "Hello from client: " <> show i
  putStrLn "Sent message to server"
  msg <- receive sock
  putStrLn $ "Received: " ++ show msg

main :: IO ()
main = withContext' $ \ctx -> do
  hSetBuffering stdout LineBuffering
  sock <- setupSocket ctx
  let clientLoop i = do
        exchangeMessage sock i
        threadDelay 100000  -- 0.1 s between messages
        clientLoop (i + 1)
  clientLoop 0
