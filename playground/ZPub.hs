{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

{-
Test of the Data.Flow.Zio publisher. Publishes serialized 'Payload's of
simulated data, in turn under the topics wave/sin and wave/cos.

  usage: zio-pub [<endpoint>]
-}

import Codec.Serialise (serialise)
import Data.ByteString.Char8 qualified as BC
import Data.ByteString.Lazy qualified as BL
import System.Environment (getArgs)
import System.IO (BufferMode (..), hSetBuffering, stdout)

import Data.Flow.Zio
  ( NameID (NameID)
  , Payload (Payload)
  , newSequence
  , pubForever
  )
import SimDatum (SimulatedDatum (..))

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  args <- getArgs
  let endpoint = case args of
        (e : _) -> e
        [] -> "tcp://*:5558"
  putStrLn $ "zio-pub publishing on " <> endpoint
  pubForever endpoint 250 produce
 where
  produce i = do
    sq <- newSequence
    let (topic, wave) = if even i then ("wave/sin", sin) else ("wave/cos", cos)
        datum = SimDat [wave (fromIntegral (i + k) / 10) | k <- [0 .. 3]] :: SimulatedDatum Double
    putStrLn $ "Publishing " <> BC.unpack topic <> " " <> show i <> ": " <> show datum
    pure (topic, BL.toStrict (serialise (Payload (NameID "zio-pub") sq datum)))
