{- | Module    : Data.Flow.Zio.PushPull
Description : Raw payload pusher and puller
Copyright   : (c) 2025 Fred Mitchell & Atomlogik
License     : MIT
Maintainer  : eltoro@atomlogik.de
Stability   : experimental
Portability : portable
-}
module Data.Flow.Zio.PushPull
  ( Attach (..)
  , pushForever
  , pullForever
  ) where

import Control.Monad (forever)
import Data.ByteString (ByteString)
import System.IO (hPutStrLn, stderr)

import Data.Flow.Zio.Common
  ( BSPayload (BSPayload, bs)
  , Message (Data)
  )
import Data.Flow.Zio.Socket
  ( Attach (..)
  , receive
  , send
  , withPull
  , withPush
  )

{- | Push payloads forever, each to one of the pullers.

  The producer is called with the running payload count, and its result is
  sent as 'Data'. There is no interval: sending waits while there is no
  puller, or while all of them have full queues, and that sets the pace.
-}
pushForever ::
  -- | endpoint to bind or connect to
  Attach ->
  -- | produce payload number @i@
  (Int -> IO ByteString) ->
  IO ()
pushForever side produce =
  withPush side $ \push -> do
    let loop i = do
          payload <- produce i
          send push (Data (BSPayload i payload))
          loop (i + 1)
    loop 0

{- | Pull payloads forever.

  'Data' payloads go to the handler. Anything else is reported on stderr and
  skipped.
-}
pullForever ::
  -- | endpoint to bind or connect to
  Attach ->
  -- | payload handler
  (ByteString -> IO ()) ->
  IO ()
pullForever side handle =
  withPull side $ \pull -> forever $ do
    received <- receive pull
    case received of
      Right (Data payload) -> handle (bs payload)
      Right msg -> complain ("unexpected " <> show msg)
      Left err -> complain err
 where
  complain err = hPutStrLn stderr ("pull: " <> err)
