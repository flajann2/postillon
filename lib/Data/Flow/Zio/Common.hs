{-# LANGUAGE OverloadedStrings #-}

{- | Module    : Data.Flow.Zio.Common
Description : Common types and protocol messages shared by Dealer and Router
Copyright   : (c) 2025 Fred Mitchell & Atomlogik
License     : MIT
Maintainer  : eltoro@atomlogik.de
Stability   : experimental
Portability : portable
-}
module Data.Flow.Zio.Common
  ( Endpoint
  , UniqueID (..)
  , BSPayload (..)
  , Message (..)
  , toFrames
  , fromFrames
  ) where

import Data.ByteString (ByteString)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Serialize (decode, encode)

-- | A ZeroMQ endpoint, e.g. @"tcp://localhost:5555"@ or @"tcp://*:5555"@.
type Endpoint = String

-- | Identity of a dealer, as seen by the router.
newtype UniqueID = UniqueID String deriving (Show, Eq, Ord)

-- | A raw payload tagged with a sequence number.
data BSPayload = BSPayload
  { bsSeq :: !Int
  , bs :: !ByteString
  }
  deriving (Show, Eq)

-- | Everything a dealer and a router can say to each other.
data Message
  = -- | a dealer announces itself to the router
    Hello
  | -- | the router asks a dealer for its next payload
    Start
  | -- | the router acknowledges a message
    Ack
  | -- | a dealer sends a payload
    Data BSPayload
  deriving (Show, Eq)

-- | Encode a message as ZeroMQ frames, with its kind in the first frame.
toFrames :: Message -> NonEmpty ByteString
toFrames Hello = "HELLO" :| []
toFrames Start = "START" :| []
toFrames Ack = "ACK" :| []
toFrames (Data (BSPayload n body)) = "DATA" :| [encode n, body]

-- | Decode ZeroMQ frames, not counting any identity frame.
fromFrames :: [ByteString] -> Either String Message
fromFrames ["HELLO"] = Right Hello
fromFrames ["START"] = Right Start
fromFrames ["ACK"] = Right Ack
fromFrames ["DATA", n, body] = (\i -> Data (BSPayload i body)) <$> decode n
fromFrames other = Left ("unexpected frames: " <> show other)
