{- | Module    : Data.Flow.Zio.Router
Description : Raw payload router
Copyright   : (c) 2025 Fred Mitchell & Atomlogik
License     : MIT
Maintainer  : eltoro@atomlogik.de
Stability   : experimental
Portability : portable
-}
module Data.Flow.Zio.Router
  ( routerForever
  ) where

import Control.Monad (forever, unless, when)
import Data.ByteString.Char8 (ByteString, unpack)
import Data.IORef (modifyIORef', newIORef, readIORef, writeIORef)
import Data.List.NonEmpty ((<|))
import Data.Set qualified as Set
import GHC.Clock (getMonotonicTime)
import System.IO (hPutStrLn, stderr)
import System.ZMQ4
  ( Event (In)
  , Poll (Sock)
  , Router (Router)
  , bind
  , poll
  , receiveMulti
  , sendMulti
  , withContext
  , withSocket
  )

import Data.Flow.Zio.Common

{- | Bind a router and loop forever.

  A dealer is registered when it sends 'Hello' or 'Data'. Every @interval@
  milliseconds the router sends 'Start' to all registered dealers.
  'Data' payloads go to the handler, and each 'Hello' or 'Data' is
  answered with 'Ack'. Anything else is reported on stderr and skipped.

  Everything runs on one thread, because ZeroMQ sockets must not be
  shared between threads; 'poll' with a timeout drives the broadcast.
-}
routerForever ::
  -- | endpoint to bind
  Endpoint ->
  -- | START interval, ms
  Int ->
  -- | payload handler
  ((UniqueID, ByteString) -> IO ()) ->
  IO ()
routerForever endpoint interval handle =
  withContext $ \ctx ->
    withSocket ctx Router $ \router -> do
      bind router endpoint
      clients <- newIORef Set.empty
      lastTick <- newIORef =<< getMonotonicTime
      let intervalS = fromIntegral interval / 1000 :: Double
          sendTo ident msg = sendMulti router (ident <| toFrames msg)
          register ident = modifyIORef' clients (Set.insert ident)
          complain err = hPutStrLn stderr ("router: " <> err)

          dispatch ident msg = case msg of
            Hello -> do
              register ident
              sendTo ident Ack
            Data payload -> do
              register ident
              handle (UniqueID (unpack ident), bs payload)
              sendTo ident Ack
            Start -> complain ("unexpected Start from " <> show ident)
            Ack -> complain ("unexpected Ack from " <> show ident)

      forever $ do
        [ready] <- poll (fromIntegral interval) [Sock router [In] Nothing]
        unless (null ready) $ do
          msg <- receiveMulti router
          case msg of
            ident : frames -> either complain (dispatch ident) (fromFrames frames)
            [] -> complain "empty message"
        now <- getMonotonicTime
        prev <- readIORef lastTick
        when (now - prev >= intervalS) $ do
          writeIORef lastTick now
          cs <- readIORef clients
          mapM_ (`sendTo` Start) (Set.toList cs)
