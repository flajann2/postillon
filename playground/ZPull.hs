module Main (main) where

{-
Test of the Data.Flow.Zio puller. Takes its share of the serialized
'Payload's of simulated data that a zio-push hands out. Run several.

  usage: zio-pull [<endpoint>]
-}

import Codec.Serialise (DeserialiseFailure, deserialiseOrFail)
import Data.ByteString (ByteString)
import Data.ByteString.Lazy qualified as BL
import System.Environment (getArgs)
import System.IO (BufferMode (..), hSetBuffering, stdout)

import Data.Flow.Zio (Attach (Connect), Payload, pullForever)
import SimDatum (SimulatedDatum)

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  args <- getArgs
  let endpoint = case args of
        (e : _) -> e
        [] -> "tcp://localhost:5559"
  pullForever (Connect endpoint) $ \bytes ->
    putStrLn $ either show show (decodePayload bytes)

-- | Decode a CBOR payload of simulated data.
decodePayload :: ByteString -> Either DeserialiseFailure
                 (Payload (SimulatedDatum Double))
decodePayload = deserialiseOrFail . BL.fromStrict
