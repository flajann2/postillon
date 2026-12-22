{-# LANGUAGE DeriveGeneric, DeriveAnyClass, DerivingStrategies #-}

-- | Simulated data shared by the zio-dealer and zio-router playground examples.
module SimDatum (SimulatedDatum(..)) where

import Data.Serialize (Serialize)
import GHC.Generics (Generic)

newtype SimulatedDatum a = SimDat [a]
  deriving stock (Show, Generic)
  deriving anyclass Serialize
