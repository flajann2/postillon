{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# OPTIONS_GHC -Wno-orphans #-}

{- | Module    : Data.Flow.Zio
Description : ZeroMQ-based data flow: stream types and dealer/router
Copyright   : (c) 2025 Fred Mitchell & Atomlogik
License     : MIT
Maintainer  : eltoro@atomlogik.de
Stability   : experimental
Portability : portable
-}
module Data.Flow.Zio
  ( module Data.Flow.Zio.Common
  , module Data.Flow.Zio.Dealer
  , module Data.Flow.Zio.Router
  , Topic (..)
  , Address (..)
  , Port (..)
  , NameID (..)
  , Sequence (..)
  , PopID (..)
  , Payload (..)
  , newSequence
  ) where

import Codec.Serialise (Serialise (..))
import Data.ULID (getULID, ulidToInteger)
import Data.WideWord.Word128 (Word128 (..))
import GHC.Generics (Generic)

import Data.Flow.Zio.Common
import Data.Flow.Zio.Dealer
import Data.Flow.Zio.Router

{- | serialise has no instance for Word128, so encode it as a pair of
Word64s, high half first.
-}
instance Serialise Word128 where
  encode (Word128 hi lo) = encode (hi, lo)
  decode = uncurry Word128 <$> decode

newtype Topic = Topic String
  deriving stock (Show, Generic)
  deriving anyclass (Serialise)

newtype Address = Address String
  deriving stock (Show, Generic)
  deriving anyclass (Serialise)

newtype Port = Port Int
  deriving stock (Show, Generic)
  deriving anyclass (Serialise)

{- | NameID is the identifier for a stream instance.
  TODO: Find a better name for this! StreamID?
-}
newtype NameID = NameID String
  deriving stock (Show, Generic)
  deriving anyclass (Serialise)

{- | Sequence ID for making sortable "UUIDs".
  If the use gets more specific, derive a new type from this.
-}
newtype Sequence = Sequence Word128
  deriving stock (Show, Eq, Ord, Generic)
  deriving anyclass (Serialise)

newtype PopID = PopID Sequence
  deriving stock (Show, Generic)
  deriving anyclass (Serialise)

-- | Payload defines the handshake flow.
data Payload a
  = Payload NameID Sequence a
  | StartStream NameID Address Sequence Port
  | PopulationIDs NameID [PopID]
  | EndStream NameID
  | NoData NameID
  deriving stock (Show, Generic)

instance (Serialise a) => Serialise (Payload a)

-- | Generate a unique, time-sortable sequence number from a ULID.
newSequence :: IO Sequence
newSequence = Sequence . fromInteger . ulidToInteger <$> getULID
