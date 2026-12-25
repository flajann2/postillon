{- | Module    : Data.Flow.Zio.Dealer
Description : Raw payload dealer
Copyright   : (c) 2025 Fred Mitchell & Atomlogik
License     : MIT
Maintainer  : eltoro@atomlogik.de
Stability   : experimental
Portability : portable
-}
module Data.Flow.Zio.Dealer
  ( dealerForever
  ) where

import Data.ByteString.Char8 (ByteString, pack)
import System.IO (hPutStrLn, stderr)
import System.ZMQ4
  ( Dealer (Dealer)
  , connect
  , receiveMulti
  , restrict
  , sendMulti
  , setIdentity
  , withContext
  , withSocket
  )

import Data.Flow.Zio.Common

{- | Connect to a router and loop forever.

  The dealer first sends 'Hello' so the router learns its identity.
  Each time the router sends 'Start', the producer is called with the
  running payload count and its result is sent back as 'Data'. Any other
  valid message ('Ack' included) is passed to the handler. Malformed
  messages are reported on stderr and skipped.
-}
dealerForever ::
  -- | router to connect to
  Endpoint ->
  -- | this dealer's identity
  UniqueID ->
  -- | produce payload number @i@
  (Int -> IO ByteString) ->
  -- | handle other router messages
  (Message -> IO ()) ->
  IO ()
dealerForever endpoint (UniqueID uniqID) produce handle =
  withContext $ \ctx ->
    withSocket ctx Dealer $ \dealer -> do
      setIdentity (restrict (pack uniqID)) dealer
      connect dealer endpoint
      let sendMsg = sendMulti dealer . toFrames
          loop i = do
            frames <- receiveMulti dealer
            case fromFrames frames of
              Right Start -> do
                payload <- produce i
                sendMsg (Data (BSPayload i payload))
                loop (i + 1)
              Right msg -> do
                handle msg
                loop i
              Left err -> do
                hPutStrLn stderr ("dealer: " <> err)
                loop i
      sendMsg Hello
      loop 0
