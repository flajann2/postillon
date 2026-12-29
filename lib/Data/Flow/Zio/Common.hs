{-# LANGUAGE OverloadedStrings #-}

{- | Module    : Data.Flow.Zio.Common
Description : Common types and protocol messages shared by all the sockets
Copyright   : (c) 2025 Fred Mitchell & Atomlogik
License     : MIT
Maintainer  : eltoro@atomlogik.de
Stability   : experimental
Portability : portable
-}
module Data.Flow.Zio.Common
  ( Endpoint
  , UniqueID
  , mkUniqueID
  , uniqueIDFromString
  , uniqueIDBytes
  , displayUniqueID
  , BSPayload (..)
  , Message (..)
  , toFrames
  , fromFrames
  ) where

import Codec.Serialise (deserialiseOrFail, serialise)
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.ByteString qualified as B
import Data.ByteString.Builder (byteStringHex, toLazyByteString)
import Data.ByteString.Char8 qualified as BC
import Data.ByteString.Lazy qualified as BL
import Data.Char (isPrint)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Text qualified as T
import Data.Text.Encoding (decodeUtf8', encodeUtf8)

-- | A ZeroMQ endpoint, e.g. @"tcp://localhost:5555"@ or @"tcp://*:5555"@.
type Endpoint = String

{- | Identity of a dealer, as seen by the router: 1 to 255 bytes, not
starting with a zero byte. The constructor is not exported, so every
'UniqueID' has passed those checks. Make one with 'mkUniqueID' or
'uniqueIDFromString'.
-}
newtype UniqueID = UniqueID ByteString deriving (Show, Eq, Ord)

-- | Make an identity from raw bytes, checking ZeroMQ's rules.
mkUniqueID :: ByteString -> Either String UniqueID
mkUniqueID bytes
  | B.null bytes = Left "identity is empty"
  | B.length bytes > 255 = Left "identity is longer than 255 bytes"
  | B.head bytes == 0 = Left "identity starts with a zero byte"
  | otherwise = Right (UniqueID bytes)

-- | Make an identity from text, encoded as UTF-8.
uniqueIDFromString :: String -> Either String UniqueID
uniqueIDFromString = mkUniqueID . encodeUtf8 . T.pack

-- | The raw bytes of an identity.
uniqueIDBytes :: UniqueID -> ByteString
uniqueIDBytes (UniqueID bytes) = bytes

-- | An identity for people to read: as text if it is text, otherwise as hex.
displayUniqueID :: UniqueID -> String
displayUniqueID (UniqueID bytes) =
  case decodeUtf8' bytes of
    Right text | T.all isPrint text -> T.unpack text
    _ -> BC.unpack (BL.toStrict (toLazyByteString (byteStringHex bytes)))

-- | A raw payload tagged with a sequence number.
data BSPayload = BSPayload
  { bsSeq :: !Int
  , bs :: !ByteString
  }
  deriving (Show, Eq)

{- | Everything a dealer and a router can say to each other. Pub\/sub and
push\/pull run one way only, and normally carry just 'Data'.
-}
data Message
  = Hello          -- ^ a dealer announces itself to the router
  | Start          -- ^ the router asks a dealer for its next payload
  | Ack            -- ^ the router acknowledges a message
  | Data BSPayload -- ^ a dealer sends a payload
  deriving (Show, Eq)

{- | Encode a message as ZeroMQ frames, with its kind in the first frame.
The sequence number is encoded as CBOR.
-}
toFrames :: Message -> NonEmpty ByteString
toFrames Hello = "HELLO" :| []
toFrames Start = "START" :| []
toFrames Ack = "ACK"     :| []
toFrames (Data (BSPayload n body)) = "DATA" :| [BL.toStrict (serialise n), body]

-- | Decode ZeroMQ frames, not counting any identity frame.
fromFrames :: [ByteString] -> Either String Message
fromFrames ["HELLO"] = Right Hello
fromFrames ["START"] = Right Start
fromFrames ["ACK"]   = Right Ack
fromFrames ["DATA", n, body] = do
  i <- first show (deserialiseOrFail (BL.fromStrict n))
  Right (Data (BSPayload i body))
fromFrames other = Left ("unexpected frames: " <> show other)
