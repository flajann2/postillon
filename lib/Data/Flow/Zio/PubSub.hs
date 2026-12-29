{- | Module    : Data.Flow.Zio.PubSub
Description : Raw payload publisher and subscriber
Copyright   : (c) 2025 Fred Mitchell & Atomlogik
License     : MIT
Maintainer  : eltoro@atomlogik.de
Stability   : experimental
Portability : portable
-}
module Data.Flow.Zio.PubSub
  ( Topic
  , pubForever
  , subForever
  ) where

import Control.Concurrent (threadDelay)
import Control.Monad (forever)
import Data.ByteString (ByteString)
import System.IO (hPutStrLn, stderr)

import Data.Flow.Zio.Common
  ( BSPayload (BSPayload, bs)
  , Endpoint
  , Message (Data)
  )
import Data.Flow.Zio.Socket
  ( Topic
  , receive
  , send
  , withPub
  , withSub
  )

{- | Bind a publisher and loop forever.

  Every @interval@ milliseconds the producer is called with the running
  payload count, and its result is sent as 'Data' to everyone subscribed to
  that topic. Payloads nobody is subscribed to are dropped, so a subscriber
  misses whatever was published before it connected.
-}
pubForever ::
  -- | endpoint to bind
  Endpoint ->
  -- | time between payloads, ms
  Int ->
  -- | produce payload number @i@, and its topic
  (Int -> IO (Topic, ByteString)) ->
  IO ()
pubForever endpoint interval produce =
  withPub endpoint $ \pub -> do
    let loop i = do
          (topic, payload) <- produce i
          send pub (topic, Data (BSPayload i payload))
          threadDelay (interval * 1000)
          loop (i + 1)
    loop 0

{- | Connect to a publisher and loop forever.

  'Data' payloads go to the handler, with the topic they were published
  under. Anything else is reported on stderr and skipped.
-}
subForever ::
  -- | publisher to connect to
  Endpoint ->
  -- | topics to subscribe to; @[""]@ for everything
  [Topic] ->
  -- | payload handler
  ((Topic, ByteString) -> IO ()) ->
  IO ()
subForever endpoint topics handle =
  withSub endpoint topics $ \sub -> forever $ do
    received <- receive sub
    case received of
      Right (topic, Data payload) -> handle (topic, bs payload)
      Right (_, msg) -> complain ("unexpected " <> show msg)
      Left err -> complain err
 where
  complain err = hPutStrLn stderr ("sub: " <> err)
