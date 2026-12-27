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

import Control.Monad (forever, when)
import Data.ByteString.Char8 (ByteString, unpack)
import Data.IORef (modifyIORef', newIORef, readIORef, writeIORef)
import Data.Set qualified as Set
import GHC.Clock (getMonotonicTime)
import System.IO (hPutStrLn, stderr)

import Data.Flow.Zio.Common
import Data.Flow.Zio.Socket (receive, send, waitReadable, withRouter)

{- | Bind a router and loop forever.

  A dealer is registered when it sends 'Hello' or 'Data'. Every @interval@
  milliseconds the router sends 'Start' to all registered dealers.
  'Data' payloads go to the handler, and each 'Hello' or 'Data' is
  answered with 'Ack'. Anything else is reported on stderr and skipped.

  Everything runs on one thread, because ZeroMQ sockets must not be
  shared between threads; 'waitReadable' drives the broadcast.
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
  withRouter endpoint $ \router -> do
    clients <- newIORef Set.empty
    lastTick <- newIORef =<< getMonotonicTime
    let intervalS = fromIntegral interval / 1000 :: Double
        register ident = modifyIORef' clients (Set.insert ident)
        complain err = hPutStrLn stderr ("router: " <> err)

        dispatch (ident, msg) = case msg of
          Hello -> do
            register ident
            send router (ident, Ack)
          Data payload -> do
            register ident
            handle (UniqueID (unpack ident), bs payload)
            send router (ident, Ack)
          Start -> complain ("unexpected Start from " <> show ident)
          Ack -> complain ("unexpected Ack from " <> show ident)

    forever $ do
      ready <- waitReadable router interval
      when ready $ receive router >>= either complain dispatch
      now <- getMonotonicTime
      prev <- readIORef lastTick
      when (now - prev >= intervalS) $ do
        writeIORef lastTick now
        cs <- readIORef clients
        mapM_ (\ident -> send router (ident, Start)) cs
