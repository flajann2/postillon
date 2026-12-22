{-# LANGUAGE OverloadedStrings #-}

-- | Module    : Data.Flow.Zio.Dealer
-- Description : Raw payload dealer
-- Copyright   : (c) 2025 Fred Mitchell & Atomlogik
-- License     : MIT
-- Maintainer  : eltoro@atomlogik.de
-- Stability   : experimental
-- Portability : portable
module Data.Flow.Zio.Dealer
  ( dealerForever
  ) where

import Data.ByteString.Char8 (ByteString, pack)
import System.ZMQ4

import Data.Flow.Zio.Common

-- | Connect to a router and loop forever.
--
--   The dealer first sends 'pHELLO' so the router learns its identity.
--   Each time the router sends 'pSTART', the producer is called with the
--   running payload count and its result is sent back. Any other message
--   from the router ('pACK' included) is passed to the handler.
dealerForever :: Endpoint                -- ^ router to connect to
              -> UniqueID                -- ^ this dealer's identity
              -> (Int -> IO ByteString)  -- ^ produce payload number @i@
              -> (ByteString -> IO ())   -- ^ handle other router messages
              -> IO ()
dealerForever endpoint (UniqueID uniqID) produce handle =
  withContext $ \ctx ->
    withSocket ctx Dealer $ \dealer -> do
      setIdentity (restrict (pack uniqID)) dealer
      connect dealer endpoint
      send dealer [] pHELLO
      let loop i = do
            msg <- receive dealer
            if msg == pSTART
              then do
                payload <- produce i
                send dealer [] payload
                loop (i + 1)
              else do
                handle msg
                loop i
      loop 0
