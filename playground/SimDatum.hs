{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}

-- | Simulated data shared by the zio-dealer and zio-router playground examples.
module SimDatum (SimulatedDatum (..)) where

import Codec.Serialise (Serialise)
import GHC.Generics (Generic)

newtype SimulatedDatum a = SimDat [a]
  deriving stock (Show, Generic)
  deriving anyclass (Serialise)
