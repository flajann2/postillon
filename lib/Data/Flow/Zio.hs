{-# LANGUAGE DeriveGeneric, DeriveAnyClass, DerivingStrategies #-}
{-# OPTIONS_GHC -Wno-orphans #-}

-- | Module    : Data.Flow.Zio
-- Description : ZeroMQ-based data flow: stream types and dealer/router
-- Copyright   : (c) 2025 Fred Mitchell & Atomlogik
-- License     : MIT
-- Maintainer  : eltoro@atomlogik.de
-- Stability   : experimental
-- Portability : portable
module Data.Flow.Zio
  ( module Data.Flow.Zio.Common
  , module Data.Flow.Zio.Dealer
  , module Data.Flow.Zio.Router
  , Topic(..)
  , Address(..)
  , Port(..)
  , NameID(..)
  , Sequence(..)
  , PopID(..)
  , Payload(..)
  , newSequence
  ) where

import Data.Serialize (Serialize(..))
import Data.ULID (getULID, ulidToInteger)
import Data.WideWord.Word128 (Word128(..))
import GHC.Generics (Generic)

import Data.Flow.Zio.Common
import Data.Flow.Zio.Dealer
import Data.Flow.Zio.Router

-- | cereal has no instance for Word128, so encode it as two Word64s.
instance Serialize Word128 where
  put (Word128 hi lo) = put hi >> put lo
  get = Word128 <$> get <*> get

newtype Topic   = Topic   String  deriving stock (Show, Generic) deriving anyclass Serialize
newtype Address = Address String  deriving stock (Show, Generic) deriving anyclass Serialize
newtype Port    = Port    Int     deriving stock (Show, Generic) deriving anyclass Serialize

-- | NameID is the identifier for a stream instance.
--   TODO: Find a better name for this! StreamID?
newtype NameID  = NameID  String  deriving stock (Show, Generic) deriving anyclass Serialize

-- | Sequence ID for making sortable "UUIDs".
--   If the use gets more specific, derive a new type from this.
newtype Sequence = Sequence Word128 deriving stock (Show, Eq, Ord, Generic) deriving anyclass Serialize

newtype PopID   = PopID   Sequence deriving stock (Show, Generic) deriving anyclass Serialize

-- | Payload defines the handshake flow.
data Payload a = Payload       NameID Sequence a
               | StartStream   NameID Address Sequence Port
               | PopulationIDs NameID [PopID]
               | EndStream     NameID
               | NoData        NameID
               deriving (Show, Generic)

instance Serialize a => Serialize (Payload a)

-- | Generate a unique, time-sortable sequence number from a ULID.
newSequence :: IO Sequence
newSequence = Sequence . fromInteger . ulidToInteger <$> getULID
