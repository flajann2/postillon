{-# LANGUAGE OverloadedStrings #-}

-- | Module    : Data.Flow.Zio.Common
-- Description : Common types and protocol tokens shared by Dealer and Router
-- Copyright   : (c) 2025 Fred Mitchell & Atomlogik
-- License     : MIT
-- Maintainer  : eltoro@atomlogik.de
-- Stability   : experimental
-- Portability : portable
module Data.Flow.Zio.Common
  ( Endpoint
  , UniqueID(..)
  , BSPayload(..)
  , pACK
  , pSTART
  , pHELLO
  ) where

import Data.ByteString.Char8 (ByteString)

-- | A ZeroMQ endpoint, e.g. @"tcp://localhost:5555"@ or @"tcp://*:5555"@.
type Endpoint = String

-- | Identity of a dealer, as seen by the router.
newtype UniqueID = UniqueID String deriving (Show, Eq, Ord)

-- | A raw payload tagged with a sequence number.
data BSPayload = BSPayload { bsSeq :: Int
                           , bs    :: ByteString
                           } deriving Show

-- | Protocol ACK: the router acknowledges a message.
pACK :: ByteString
pACK = "ACK"

-- | Protocol START: the router asks a dealer for its next payload.
pSTART :: ByteString
pSTART = "START"

-- | Protocol HELLO: a dealer announces itself to the router.
pHELLO :: ByteString
pHELLO = "HELLO"
