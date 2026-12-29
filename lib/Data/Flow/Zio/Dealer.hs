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

import Data.ByteString (ByteString)
import System.IO (hPutStrLn, stderr)

import Data.Flow.Zio.Common
  ( BSPayload (BSPayload)
  , Endpoint
  , Message (Data, Hello, Start)
  , UniqueID
  )
import Data.Flow.Zio.Socket
  ( receive
  , send
  , withDealer
  )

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
dealerForever endpoint uid produce handle =
  withDealer endpoint uid $ \dealer -> do
    let loop i = do
          received <- receive dealer
          case received of
            Right Start -> do
              payload <- produce i
              send dealer (Data (BSPayload i payload))
              loop (i + 1)
            Right msg -> do
              handle msg
              loop i
            Left err -> do
              hPutStrLn stderr ("dealer: " <> err)
              loop i
    send dealer Hello
    loop 0
