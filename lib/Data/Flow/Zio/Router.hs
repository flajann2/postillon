{-# LANGUAGE OverloadedStrings #-}

-- | Module    : Data.Flow.Zio.Router
-- Description : Raw payload router
-- Copyright   : (c) 2025 Fred Mitchell & Atomlogik
-- License     : MIT
-- Maintainer  : eltoro@atomlogik.de
-- Stability   : experimental
-- Portability : portable
module Data.Flow.Zio.Router
  ( routerForever
  ) where

import Control.Monad (forever, unless, when)
import Data.ByteString.Char8 (ByteString, unpack)
import Data.IORef
import Data.List.NonEmpty (NonEmpty(..))
import qualified Data.Set as Set
import GHC.Clock (getMonotonicTime)
import System.ZMQ4

import Data.Flow.Zio.Common

-- | Bind a router and loop forever.
--
--   Every dealer that sends anything is registered. Every @interval@
--   milliseconds the router sends 'pSTART' to all registered dealers.
--   Payloads (anything other than 'pHELLO') go to the handler, and each
--   message is answered with 'pACK'.
--
--   Everything runs on one thread, because ZeroMQ sockets must not be
--   shared between threads; 'poll' with a timeout drives the broadcast.
routerForever :: Endpoint                            -- ^ endpoint to bind
              -> Int                                 -- ^ START interval, ms
              -> ((UniqueID, ByteString) -> IO ())   -- ^ payload handler
              -> IO ()
routerForever endpoint interval handle =
  withContext $ \ctx ->
    withSocket ctx Router $ \router -> do
      bind router endpoint
      clients  <- newIORef Set.empty
      lastTick <- newIORef =<< getMonotonicTime
      let intervalS = fromIntegral interval / 1000 :: Double
      forever $ do
        [ready] <- poll (fromIntegral interval) [Sock router [In] Nothing]
        unless (null ready) $ do
          msg <- receiveMulti router
          case msg of
            [ident, content] -> do
              modifyIORef' clients (Set.insert ident)
              when (content /= pHELLO) $
                handle (UniqueID (unpack ident), content)
              sendMulti router (ident :| [pACK])
            _ -> pure ()  -- ignore malformed messages
        now  <- getMonotonicTime
        prev <- readIORef lastTick
        when (now - prev >= intervalS) $ do
          writeIORef lastTick now
          cs <- readIORef clients
          mapM_ (\c -> sendMulti router (c :| [pSTART])) (Set.toList cs)
